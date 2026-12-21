#!/usr/bin/env python3
"""Filter one Massive trades_v1 day (uncompressed CSV on stdin) to auction
prints and write a compact auction_cross CSV.

Does not keep the raw trades file. Stdlib only. The picker matches
lib/auction.R: listing-exchange cond 17, else any 17, else the same for
25; close is cond 8 then 19. Official open/close (16/15) are never used.

Universe CSV columns: ticker, type, primary_exchange, listing_ex_id.
Only tickers that appear in the day's file are written. A universe name
that does not trade that day is omitted, not flagged no_massive_trades.
"""
from __future__ import annotations

import argparse
import csv
import datetime as dt
import sys
from collections import defaultdict

COND_OPEN_TRADE = 17
COND_OPENING_PRINTS = 25
COND_CLOSE_PRINT = 8
COND_CLOSE_TRADE = 19

TZ = dt.timezone(dt.timedelta(hours=-5))  # filled per date for DST below


def et_zone(date: dt.date) -> dt.tzinfo:
    """America/New_York offset for this calendar date (DST or standard)."""
    # Compute DST the same way the OS would: attach the zone and read utcoffset.
    try:
        from zoneinfo import ZoneInfo

        return ZoneInfo("America/New_York")
    except Exception:
        # Fallback: US DST, second Sunday in March to first Sunday in November.
        def nth_sunday(year, month, n):
            d = dt.date(year, month, 1)
            d += dt.timedelta(days=(6 - d.weekday()) % 7)
            d += dt.timedelta(weeks=n - 1)
            return d

        start = nth_sunday(date.year, 3, 2)
        end = nth_sunday(date.year, 11, 1)
        hours = -4 if start <= date < end else -5
        return dt.timezone(dt.timedelta(hours=hours))


def et_ns(date: dt.date, hms: str, zone: dt.tzinfo) -> int:
    h, m, s = [int(x) for x in hms.split(":")]
    t = dt.datetime(date.year, date.month, date.day, h, m, s, tzinfo=zone)
    return int(t.timestamp() * 1e9)


def add_minutes(hms: str, minutes: int) -> str:
    h, m, s = [int(x) for x in hms.split(":")]
    total = h * 60 + m + minutes
    return f"{total // 60:02d}:{total % 60:02d}:{s:02d}"
#
def parse_conds(raw) -> list:
    if raw is None:
        return []
    text = str(raw).strip().strip('"').strip("'")
    if not text:
        return []
    out = []
    for part in text.split(","):
        part = part.strip()
        if not part:
            continue
        try:
            out.append(int(part))
        except ValueError:
            continue
    return out


def sip_ts(row: dict) -> int:
    for key in ("sip_timestamp", "participant_timestamp", "timestamp"):
        raw = row.get(key)
        if raw is None or raw == "":
            continue
        try:
            return int(raw)
        except ValueError:
            try:
                return int(float(raw))
            except ValueError:
                continue
    return 0


def pack(row: dict, conds: list) -> dict:
    try:
        px = float(row.get("price") or "nan")
    except ValueError:
        px = float("nan")
    try:
        sz = float(row.get("size") or 0)
    except ValueError:
        sz = 0.0
    try:
        ex = int(float(row.get("exchange") or "nan"))
    except ValueError:
        ex = None
    return {
        "px": px,
        "sz": sz if sz == sz else 0.0,
        "ex": ex,
        "cond": ",".join(str(c) for c in conds),
        "conds": conds,
        "ts": sip_ts(row),
    }
#
def fmt_ts(ns: int, zone: dt.tzinfo) -> str:
    if not ns:
        return ""
    t = dt.datetime.fromtimestamp(ns / 1e9, tz=zone)
    return t.strftime("%Y-%m-%d %H:%M:%S.%f")


def has_cond(rec: dict, code: int) -> bool:
    return code in rec["conds"]


def on_list(recs: list, listing_ex_id) -> list:
    if listing_ex_id is None:
        return []
    lid = int(listing_ex_id)
    return [r for r in recs if r["ex"] is not None and int(r["ex"]) == lid]
#
def pick_largest(recs: list):
    if not recs:
        return None
    return max(recs, key=lambda r: r["sz"])


def pick_cross(
    recs: list, listing_ex_id, primary_code: int, fallback_code: int, side: str
):
    """Return (chosen, how) or (None, None). side is 'open' or 'close'."""
    tag = "cond17" if primary_code == COND_OPEN_TRADE else "cond8"
    fb = "cond25" if fallback_code == COND_OPENING_PRINTS else "cond19"
    for code, label in ((primary_code, tag), (fallback_code, fb)):
        hits = [r for r in recs if has_cond(r, code)]
        listed = on_list(hits, listing_ex_id)
        if listed:
            how = (
                f"sole_listing_ex_{label}"
                if len(listed) == 1
                else f"largest_listing_ex_{label}"
            )
            return pick_largest(listed), how
        if hits:
            how = (
                f"only_any_ex_{label}" if len(hits) == 1 else f"largest_any_ex_{label}"
            )
            return pick_largest(hits), how
    return None, None


def load_universe(path: str) -> dict:
    out = {}
    with open(path, newline="") as f:
        for row in csv.DictReader(f):
            ticker = (row.get("ticker") or "").strip()
            if not ticker:
                continue
            lid = row.get("listing_ex_id") or ""
            try:
                listing_ex_id = int(float(lid)) if lid != "" else None
            except ValueError:
                listing_ex_id = None
            out[ticker] = {
                "listing_ex": (row.get("primary_exchange") or "").strip() or None,
                "listing_ex_id": listing_ex_id,
            }
    return out
#
def read_buckets(
    universe: dict, t_open0: int, t_open1: int, t_close0: int, t_close1: int
):
    """Read the day's trades CSV from stdin and keep auction-window prints
    per universe ticker.  Returns (buckets, n_in, status); status is 2 when
    stdin has no header."""
    buckets = defaultdict(lambda: {"open": [], "close": [], "seen": False})
    reader = csv.DictReader(sys.stdin)
    if reader.fieldnames is None:
        print("auction_flat.py: no header on stdin", file=sys.stderr)
        return None, 0, 2

    n_in = 0
    for row in reader:
        n_in += 1
        ticker = row.get("ticker")
        if ticker not in universe:
            continue
        rec = buckets[ticker]
        rec["seen"] = True
        conds = parse_conds(row.get("conditions"))
        is_open = COND_OPEN_TRADE in conds or COND_OPENING_PRINTS in conds
        is_close = COND_CLOSE_PRINT in conds or COND_CLOSE_TRADE in conds
        if not is_open and not is_close:
            continue
        ts = sip_ts(row)
        if is_open and t_open0 <= ts < t_open1:
            rec["open"].append(pack(row, conds))
        elif is_close and t_close0 <= ts < t_close1:
            rec["close"].append(pack(row, conds))
    return buckets, n_in, 0
#
def write_rows(out_path: str, date: str, universe: dict, buckets, zone: dt.tzinfo):
    """Pick the open and close cross per seen ticker and write the compact
    auction CSV.  Returns (n_out, n_open, n_close)."""
    fields = [
        "date",
        "ticker",
        "listing_ex",
        "listing_ex_id",
        "open_px",
        "open_sz",
        "open_t",
        "open_ex",
        "open_cond",
        "open_how",
        "close_px",
        "close_sz",
        "close_t",
        "close_ex",
        "close_cond",
        "close_how",
        "no_auction_open",
        "no_auction_close",
        "no_massive_trades",
        "source",
    ]
    n_out = 0
    n_open = 0
    n_close = 0
    with open(out_path, "w", newline="") as f:
        w = csv.DictWriter(f, fieldnames=fields)
        w.writeheader()
        for ticker, rec in buckets.items():
            if not rec["seen"]:
                continue
            meta = universe[ticker]
            ox, oh = pick_cross(
                rec["open"],
                meta["listing_ex_id"],
                COND_OPEN_TRADE,
                COND_OPENING_PRINTS,
                "open",
            )
            cx, ch = pick_cross(
                rec["close"],
                meta["listing_ex_id"],
                COND_CLOSE_PRINT,
                COND_CLOSE_TRADE,
                "close",
            )
            if ox is None:
                oh = "no_auction"
            else:
                n_open += 1
            if cx is None:
                ch = "no_close_auction"
            else:
                n_close += 1
#
            w.writerow(
                {
                    "date": date,
                    "ticker": ticker,
                    "listing_ex": meta["listing_ex"] or "",
                    "listing_ex_id": meta["listing_ex_id"]
                    if meta["listing_ex_id"] is not None
                    else "",
                    "open_px": "" if ox is None else ox["px"],
                    "open_sz": "" if ox is None else ox["sz"],
                    "open_t": "" if ox is None else fmt_ts(ox["ts"], zone),
                    "open_ex": (
                        "" if ox is None
                        else (ox["ex"] if ox["ex"] is not None else "")
                    ),
                    "open_cond": "" if ox is None else ox["cond"],
                    "open_how": oh or "",
                    "close_px": "" if cx is None else cx["px"],
                    "close_sz": "" if cx is None else cx["sz"],
                    "close_t": "" if cx is None else fmt_ts(cx["ts"], zone),
                    "close_ex": (
                        "" if cx is None
                        else (cx["ex"] if cx["ex"] is not None else "")
                    ),
                    "close_cond": "" if cx is None else cx["cond"],
                    "close_how": ch or "",
                    "no_auction_open": 1 if ox is None else 0,
                    "no_auction_close": 1 if cx is None else 0,
                    "no_massive_trades": 0,
                    "source": "flatfile",
                }
            )
            n_out += 1
    return n_out, n_open, n_close
#
def main() -> int:
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("--date", required=True, help="YYYY-MM-DD")
    p.add_argument("--universe", required=True, help="CSV of tickers to keep")
    p.add_argument("--out", required=True, help="compact auction CSV to write")
    p.add_argument("--half-day", action="store_true", help="use 13:00 close bell")
    p.add_argument("--close-bell", default="", help="HH:MM:SS override for the close")
    args = p.parse_args()

    date = dt.date.fromisoformat(args.date)
    zone = et_zone(date)
    close_bell = args.close_bell or ("13:00:00" if args.half_day else "16:00:00")
    t_open0 = et_ns(date, "09:30:00", zone)
    t_open1 = et_ns(date, "09:45:00", zone)
    t_close0 = et_ns(date, close_bell, zone)
    t_close1 = et_ns(date, add_minutes(close_bell, 15), zone)

    universe = load_universe(args.universe)
    if not universe:
        print("auction_flat.py: empty universe", file=sys.stderr)
        return 2
    buckets, n_in, status = read_buckets(
        universe, t_open0, t_open1, t_close0, t_close1
    )
    if status != 0:
        return status

    n_out, n_open, n_close = write_rows(
        args.out, args.date, universe, buckets, zone
    )

    print(
        f"auction_flat.py date={args.date} stdin_rows={n_in} "
        f"written={n_out} with_open={n_open} with_close={n_close}",
        file=sys.stderr,
        flush=True,
    )
    return 0


if __name__ == "__main__":
    sys.exit(main())
