# massive

US stock bars from Massive (formerly Polygon), in MariaDB, plus a
current instrument master, corporate actions, a market calendar,
opening and closing auction prints, and opening-cross size predictions.

`fill-daily` is a record of the present, for debugging: it fetches one
day, default today, and replaces that day. Everything that goes in
stays. The open is field `o` of the grouped daily endpoint, which is
the first consolidated print, not the auction.

`fill-auctions` is the auction print history. It writes one row per
ticker per session to `massive.auction_cross`. The nightly job covers
active common shares (CS), ADR common (ADRC), and ETF-form products
(ETF, ETS, ETV) listed on XNYS, XNAS, ARCX, XASE, BATS, or IEXG, taken
from `massive.tickers`. Preferred shares, warrants, units, rights,
structured products, ETNs, and closed-end funds (FUND) are left out.
Inactive names of the same types are included only in the flat-file
backfill.

Reference data (tickers, splits, dividends, holidays) is also on the
Starter plan. Those jobs do a full replace of their tables.

## Setup

```
echo 'YOUR_KEY' > ~/.massive
chmod 600 ~/.massive
mysql < etc/schema.sql
```

On an existing database, apply the auction tables with
`mysql < etc/schema-auction.sql`, and the prediction table with
`mysql < etc/schema-open-cross-pred.sql`.

`~/.my.cnf` supplies the database user, password, and host. The
script connects to the `massive` database.

The REST API key is the contents of `~/.massive`. Flat-file S3 keys
are a standard AWS shared-credentials file at `~/.massive.s3`, profile
`default`. The aws CLI is pointed at it with
`AWS_SHARED_CREDENTIALS_FILE=~/.massive.s3`. Neither file is printed
or parsed by these scripts.

Needs the `robr` R package, 0.0.2.02 or later (`read_key_file`,
`release_version`, `db_disconnect_quietly`, and the `on.error` hook in
`make_error_function`); it is published alongside this repo:
`remotes::install_github("steelenator/robr")`. Also needs the R
packages DBI, RMariaDB, docopt and httr2, and MariaDB or MySQL.
`load-auction-flatfiles` also needs `aws` (the AWS CLI) and
`python3` on PATH; the filter uses only the Python standard library.

## Use

```
fill-daily              # today
fill-daily 2026-11-09   # one session, for a re-check
fill-daily --alert      # email the error to the current user on failure

fill-tickers            # active US stocks universe
fill-actions            # full splits + dividends history
fill-calendar           # upcoming holidays and early closes

fill-auctions           # today's open and close auctions, at 17:00
fill-auctions 2026-11-23 2026-11-27   # a date range (e.g. from 2026-11-23)

fill-open-cross-pred    # next trading day's opening-cross size predictions
fill-open-cross-pred 2017-03-30 2026-11-27   # backfill

# flat-file backfill: on a temporary backfill instance, not on the
# main database server (see below)
load-auction-flatfiles --jobs 8
load-auction-flatfiles --jobs 8 2016-11-28 2020-12-31
load-auction-flatfiles --dump-only

# later, on the main database server, after the close
nice -n 19 ionice -c 3 load-auction-dump --alert
```

`fill-auctions` uses 09:30-09:45 and close-bell to +15 minutes (13:00
on half days). The picker takes the largest listing-exchange cond 17,
else any 17, else the same for cond 25; close is cond 8 then 19. It
never uses official open or close (16/15). Workers are niced and
paced; the first HTTP 401 or 403 stops the run. A rerun upserts
`source=rest` rows and leaves experiment and flatfile rows alone
unless you pass `--overwrite`.

`fill-open-cross-pred` needs the Sharadar tables `sharadar.stocks` and
`sharadar.extract_tickermap` (built by the `sharadar` repo, published
alongside this one) for the ADV21 inputs. It writes one row per ticker to
`massive.open_cross_pred` for a session's opening cross, using only
data from before that open. The default date is the next trading day,
so the nightly job runs after `fill-auctions` and is ready before the
next open. The crontab chains the two on the 17:00 line
(`fill-auctions --alert && fill-open-cross-pred --alert`) so a failed
auction pull does not emit stale predictions. Ratios are `exp()` of
the trailing-20 type-7 quantiles of `log(open_sz / ADV21)`, matching
the baseline from a 10-year study (p10 coverage about 15%). ADV21
comes from `sharadar.stocks` (full SEP), not `extract_daily`.
`extract_daily` stores the current ticker on historical rows (ANSS
appears as ANSS1, PASG as RMTX), so a raw ticker join misses renamed
and delisted names, and it is a narrower extract. Shares ADV is the
mean as-traded volume (`volume * close / closeunadj`; Sharadar's
`volume` is split-adjusted) over the prior 21 sessions (min 10), grouped
by permaticker via `extract_tickermap`; dollars ADV is the mean of
`closeunadj` times as-traded volume over the same window, not
`extract_daily.dollarvolume` (that column uses split-adjusted close).
Massive tickers are matched to Sharadar by exact ticker, then
`.` → `-` (class shares like BRK.B already match with the dot), then
a date-aware permaticker lookup. ETF and other fund products have no
Sharadar price history on this host (the `funds` ticker universe is
loaded, but there is no funds price table), so those rows are stored
with NULL ADV and quantiles. Share and dollar quantiles are the ratio
times that date's ADV21. A date range backfills; already-filled dates
are skipped unless you pass `--rerun`. Use `--database` / `--table`
to write a scratch copy. On a backfill instance whose home directory
is shared with the main server, pass `--socket` (local MySQL), because
the shared `~/.my.cnf` points at the main database. Such a connection
is refused if the host name starts with `prod` or is listed in
`MASSIVE_FORBIDDEN_HOSTS` (comma-separated).

## Flat-file backfill

Run the backfill on a temporary instance with its own local MySQL, not
against the main database. If the home directory is shared between the
two (for example over a network file system), `~/.my.cnf` on the
backfill instance is the same file as on the main server and would
point at the main database. `load-auction-flatfiles` therefore defaults
to the local MySQL socket `/var/lib/mysql/mysql.sock` and refuses a
production hostname (one starting with `prod`, or listed in
`MASSIVE_FORBIDDEN_HOSTS`). The local copy needs `massive.tickers`
(and the `calendar` tables, if you use them) before the backfill. The
script creates `massive.auction_cross` and `auction_loaded` there from
`etc/schema-auction.sql`.

```
# 1. Start a temporary instance with MariaDB/MySQL, and check out this
#    repo there. Load massive.tickers (fill-tickers) if it is missing.

# 2. On the backfill instance, from the repo checkout:
load-auction-flatfiles --jobs 8 --alert

# 3. That streams each day's trades file from
#    s3://flatfiles/us_stocks_sip/trades_v1/... at https://files.massive.com,
#    gunzips and filters it, and inserts locally. The raw file is never
#    written to disk. --jobs 8 (default 1; 8 suits a large instance with
#    local NVMe storage) processes that many trading days at once.
#    Already-ok dates in auction_loaded are skipped unless --rerun. The
#    first S3 401 or 403 stops every job. Keys are never printed.

# 4. When the range finishes, the script dumps auction_cross and the
#    flatfile rows of auction_loaded with INSERT IGNORE, gzipped, to
#    ~/tmp/auction_cross.sql.gz, plus ~/tmp/auction_cross.manifest
#    (totals and per-date row counts). Put the dump where the main
#    server can read it (a shared home, or copy it). Then the backfill
#    instance can be terminated.

# 5. Later, on the main database server, after the close:
nice -n 19 ionice -c 3 load-auction-dump --alert

# 6. load-auction-dump applies the dump to the main massive DB with
#    INSERT IGNORE (existing rows from other sources win), then checks
#    that every dumped date has at least as many auction_cross rows in
#    the target as the manifest, and that auction_loaded flatfile ok
#    days meet the manifest. source=flatfile counts in the target can
#    be lower than the dump total where rows from other sources already
#    held the same (date, ticker) keys.

# 7. Only after that verify succeeds, delete the dump:
#    rm -f ~/tmp/auction_cross.sql.gz ~/tmp/auction_cross.manifest
```

`--host`, `--socket`, `--user`, and `--defaults-file` override the
local socket if you need to. `--dump PATH` and `--manifest PATH`
override the dump destinations. `--dump-only` writes the dump from
tables already loaded on the backfill instance; `--skip-dump` leaves
them there without writing the file. The default date range is
2016-11-28 through the latest session whose flat file should already
be published (11:00 ET the following day).

Other options: `--quiet` (warnings and errors only), `--verbose`
(debug logging), `--debug` (save `<program>.dump` on error).

Logs go to standard output; there is no separate log file. The
crontab appends them to `~/log/massive.txt`. Logging and alerting
use robr `logr_*` and `make_error_function`.

## Read

```sql
SELECT ticker, open FROM massive.daily WHERE date = CURDATE();

SELECT ticker, name, type, primary_exchange FROM massive.tickers WHERE ticker = 'AAPL';

SELECT * FROM massive.splits WHERE ticker = 'NVDA' ORDER BY execution_date DESC;

SELECT date, exchange, name, status FROM massive.holidays ORDER BY date;

SELECT ticker, open_px, open_sz, open_how, close_px, close_sz, close_how, source
  FROM massive.auction_cross
 WHERE date = '2026-11-25' AND ticker = 'AAPL';

SELECT ticker, n_obs, adv21_shares, p10_ratio, p50_ratio, p90_ratio,
       p10_shares, p10_dollars, frac_no_open
  FROM massive.open_cross_pred
 WHERE date = '2026-11-25' AND ticker = 'AAPL';
```

## Scheduling

`etc/crontab` shows the schedule used in production. Its lines call
`is-trading-day`, a small helper that is not part of this repo; replace
it with your own trading-day check, or drop it and let the jobs run
(they handle non-trading days by finding no data). `PATH=bin:...` in
that file assumes the repo's `bin` directory is on `PATH`.

## License

MIT. See `LICENSE`.
