### Auction-print helpers for fill-auctions and the loaders.
###
### Picker (same as the 2026-11-24 experiment fetcher, tightened):
###   open:  largest listing-exchange cond 17, else any 17, else the
###          same for cond 25.  Never official open (16).
###   close: listing-exchange cond 8, else any 8, else the same for 19.
###          Never official close (15).
### Windows are 09:30-09:45 and close-bell to +15 minutes (13:00 on
### half days).  Pre-open VWAP is not fetched.
###
### The REST key is massive.api.key() / robr::read_key_file("~/.massive")
### and is never printed or logged.

## ---- command-line options ----------------------------------------------

## Parse a YYYY-MM-DD argument.  NULL or "" means not given and returns NA.
## A bad value prints the usage text in the caller's global "doc" and exits 1.
parse.date <- function(x, label)
{
    if (getOption("warn") > 0) {
        stopifnot(
            is.null(x) || (is.character(x) && length(x) == 1),
            is_string(label)
        )
    }
    if (is.null(x) || !nzchar(x)) {
        return(NA_character_)
    }
    ok <- grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", x) &&
        !is.na(as.Date(x, format = "%Y-%m-%d", optional = TRUE))
    if (!ok) {
        cat(sprintf("bad %s %s; use YYYY-MM-DD\n\n", label, x))
        cat(doc)
        quit(status = 1)
    }
    return(x)
}

## Value of docopt option "name" from the caller's global "opt",
## or default when the option is absent or empty.
opt.or <- function(name, default)
{
    if (getOption("warn") > 0) {
        stopifnot(is_string(name))
    }
    x <- opt[[name]]
    if (is.null(x) || !nzchar(x)) {
        return(default)
    }
    return(x)
}

auction.pace.s <- function()
{
    pace <- as.numeric(Sys.getenv("AUCTION_PACE_S", "0.15"))
    return(if (!is.finite(pace) || pace < 0) 0.15 else pace)
}

auction.auth.stop.path <- function()
{
    path <- Sys.getenv("AUCTION_AUTH_STOP", "")
    return(if (nzchar(path)) path else file.path(tempdir(), "AUCTION_AUTH_STOP"))
}

auction.types <- c("CS", "ADRC", "ETF", "ETS", "ETV")
auction.listing.mics <- c("XNYS", "XNAS", "ARCX", "XASE", "BATS", "IEXG")

## Fallback Massive exchange ids when /v3/reference/exchanges is down.
auction.exch.fallback <- c(
    XNYS = 10L, NYSE = 10L,
    XNAS = 12L, NASDAQ = 12L, "NASDAQ NMS" = 12L,
    XASE = 11L, AMEX = 11L, NYSEMKT = 11L, NYSEAMERICAN = 11L,
    ARCX = 13L, NYSEARCA = 13L, ARCA = 13L,
    BATS = 8L, BZX = 8L,
    IEXG = 19L, IEX = 19L
)

COND_OPEN_TRADE      <- 17L
COND_OFFICIAL_OPEN   <- 16L
COND_OPENING_PRINTS  <- 25L
COND_CLOSE_PRINT     <- 8L
COND_CLOSE_TRADE     <- 19L
COND_OFFICIAL_CLOSE  <- 15L
COND_REOPENING       <- 18L
COND_REOPENING_PRINTS <- 28L

auction.redact <- function(x)
{
    text <- paste(as.character(x), collapse = " ")
    key <- try(massive.api.key(), silent = TRUE)
    if (!inherits(key, "try-error") && is.character(key) && nzchar(key[1])) {
        text <- gsub(key[1], "<redacted>", text, fixed = TRUE)
    }
    return(gsub("apiKey=[^&[:space:]]+", "apiKey=<redacted>", text))
}

auction.et_ns <- function(date, hms)
{
    if (getOption("warn") > 0) {
        stopifnot(
            length(date) == 1,
            !is.na(date),

            is_string(hms)
        )
    }

    t <- as.POSIXct(paste(as.character(date), hms), tz = "America/New_York")
    return(as.numeric(t) * 1e9)
}

auction.fmt_ts <- function(ns)
{
    if (getOption("warn") > 0) {
        stopifnot(is.null(ns) || length(ns) == 1)
    }

    if (is.null(ns) || length(ns) == 0 || is.na(ns)) return(NA_character_)
    return(format(
        as.POSIXct(as.numeric(ns) / 1e9, origin = "1970-01-01", tz = "America/New_York"),
        "%Y-%m-%d %H:%M:%OS6"
    ))
}

auction.add_hms <- function(hms, minutes)
{
    if (getOption("warn") > 0) {
        stopifnot(
            is_string(hms),

            length(minutes) == 1,

            is.numeric(minutes)
        )
    }

    parts <- as.integer(strsplit(hms, ":", fixed = TRUE)[[1]])
    total <- parts[1] * 60L + parts[2] + as.integer(minutes)
    return(sprintf("%02d:%02d:%02d", total %/% 60L, total %% 60L, parts[3] %||% 0L))
}

auction.sip <- function(r)
{
    if (getOption("warn") > 0) {
        stopifnot(is.list(r))
    }

    ts <- r$sip_timestamp %||% r$participant_timestamp %||% r$timestamp %||% NA_real_
    return(as.numeric(ts))
}

auction.conds <- function(r)
{
    if (getOption("warn") > 0) {
        stopifnot(is.list(r))
    }

    return(as.integer(unlist(r$conditions)))
}

auction.has_cond <- function(r, code)
{
    if (getOption("warn") > 0) {
        stopifnot(
            is.list(r),

            is_scalar(code)
        )
    }

    return(isTRUE(as.integer(code) %in% auction.conds(r)))
}

auction.conds_of <- function(r)
{
    if (getOption("warn") > 0) {
        stopifnot(is.list(r))
    }

    return(paste(unlist(r$conditions), collapse = ","))
}

## ---- HTTP --------------------------------------------------------------

auction.perform <- function(
    req,
    what = "request")
{
    if (getOption("warn") > 0) {
        stopifnot(
            inherits(req, "httr2_request"),

            is_string(what)
        )
    }

    retry.max <- 3L
    backoff <- c(1, 3, 8)
    last.err <- NULL
    for (attempt in seq_len(retry.max)) {
        resp <- try(
            httr2::req_error(req, is_error = function(r) FALSE) |>
                httr2::req_timeout(60) |>
                httr2::req_perform(),
            silent = TRUE
        )
        if (inherits(resp, "try-error")) {
            last.err <- auction.redact(resp)
            Sys.sleep(backoff[min(attempt, length(backoff))])
            next
        }
        status <- httr2::resp_status(resp)
        if (status %in% c(401L, 403L)) {
            msg <- sprintf("AUTH/ENTITLEMENT HTTP %s on %s", status, what)
            try(writeLines(msg, auction.auth.stop.path()), silent = TRUE)
            stop(msg, call. = FALSE)
        }
        if (status == 429 || status >= 500) {
            last.err <- sprintf("HTTP %s on %s", status, what)
            Sys.sleep(backoff[min(attempt, length(backoff))])
            next
        }
        body <- try(httr2::resp_body_json(resp), silent = TRUE)
        if (inherits(body, "try-error") || !is.list(body)) {
            last.err <- sprintf("bad body HTTP %s on %s", status, what)
            Sys.sleep(backoff[min(attempt, length(backoff))])
            next
        }
        return(list(status = status, body = body))
    }
    stop(
        sprintf("%s failed after %s tries: %s", what, retry.max, last.err),
        call. = FALSE
    )
}

auction.fetch_trades <- function(
    ticker, t0.ns, t1.ns, keep.fn,
    label = "trades")
{
    if (getOption("warn") > 0) {
        stopifnot(
            is_string(ticker),

            is_scalar(t0.ns),

            is_scalar(t1.ns),

            is.function(keep.fn),

            is_string(label)
        )
    }

    url <- paste0(massive.base.url, "/v3/trades/", ticker)
    a <- sprintf("%.0f", t0.ns)
    b <- sprintf("%.0f", t1.ns)
    api.key <- massive.api.key()
    kept <- list()
    pages <- 0L
    n.seen <- 0L
    next.url <- NULL

    repeat {
        if (file.exists(auction.auth.stop.path())) {
            stop("AUTH/ENTITLEMENT stop file present", call. = FALSE)
        }
        pages <- pages + 1L
        req <- if (is.null(next.url)) {
            httr2::request(url) |>
                httr2::req_url_query(
                    timestamp.gte = a, timestamp.lt = b,
                    limit = 50000L, order = "asc", apiKey = api.key
                )
        } else {
            ## next_url does not include apiKey.  Following it raw is HTTP 401.
            ## Never log next_url.
            parsed <- httr2::url_parse(next.url)
            q <- parsed$query %||% list()
            q$apiKey <- NULL
            parsed$query <- q
            httr2::request(httr2::url_build(parsed)) |>
                httr2::req_url_query(apiKey = api.key)
        }
        rec <- auction.perform(req, what = sprintf("%s %s page %d", label, ticker, pages))
        if (rec$status != 200) {
            stop(
                sprintf("HTTP %s on %s page %d", rec$status, label, pages),
                call. = FALSE
            )
        }
        res <- rec$body$results
        if (length(res)) {
            for (r in res) {
                n.seen <- n.seen + 1L
                if (isTRUE(keep.fn(r))) {
                    kept[[length(kept) + 1L]] <- r
                }
            }
        }
        next.url <- rec$body$next_url
        if (is.null(next.url) || pages >= 200L) break
        Sys.sleep(auction.pace.s())
    }
    if (!is.null(next.url) && pages >= 200L) {
        warning(sprintf("%s %s hit 200 pages with more remaining", label, ticker))
    }
    return(list(pages = pages, n.seen = n.seen, trades = kept, requests = pages))
}

## ---- reference ---------------------------------------------------------
auction.exch_map <- function(api.key = massive.api.key())
{
    if (getOption("warn") > 0) {
        stopifnot(is_string(api.key))
    }

    map <- auction.exch.fallback
    rec <- try(
        {
            results <- massive.fetch.paginated(
                "v3/reference/exchanges",
                query = list(asset_class = "stocks"),
                api.key = api.key
            )
            results
        },
        silent = TRUE
    )
    if (inherits(rec, "try-error") || is.null(rec) || !length(rec)) {
        return(map)
    }
    for (r in rec) {
        id <- suppressWarnings(as.integer(r$id %||% r$exchange_id %||% NA))
        if (!is.finite(id)) next
        for (key in c(r$mic, r$code, r$abbrev, r$name, r$operating_mic)) {
            if (is.null(key) || !nzchar(as.character(key))) next
            map[[toupper(as.character(key))]] <- id
        }
    }
    return(map)
}

auction.listing_ex_id <- function(
    listing.ex,
    exch.map = auction.exch.fallback)
{
    if (getOption("warn") > 0) {
        stopifnot(is.null(listing.ex) || length(listing.ex) == 1)
    }

    if (is.null(listing.ex) || is.na(listing.ex) || !nzchar(as.character(listing.ex))) {
        return(NA_integer_)
    }
    key <- toupper(gsub("\\..*$", "", as.character(listing.ex)))
    if (key %in% c("NASDAQ NMS", "NASDAQ.NMS", "XNMS")) key <- "NASDAQ"
    id <- unname(exch.map[key])
    return(if (length(id) == 0 || is.na(id)) NA_integer_ else as.integer(id))
}

## Active CS / ADRC / ETF-form names on a listing exchange, from massive.tickers.
auction.universe <- function(db)
{
    if (getOption("warn") > 0) {
        stopifnot(is_database(db))
    }

    df <- DBI::dbGetQuery(
        db,
        paste(
            "SELECT ticker, type, primary_exchange",
            "FROM tickers",
            "WHERE type IN ('CS','ADRC','ETF','ETS','ETV')",
            "  AND primary_exchange IN ('XNYS','XNAS','ARCX','XASE','BATS','IEXG')"
        )
    )
    if (nrow(df) == 0) stop("auction universe is empty; is massive.tickers loaded?")
    return(df)
}

## Active plus inactive, for the flat-file backfill.  Inactive names come
## from /v3/reference/tickers?active=false and are not written to tickers.
auction.universe_with_inactive <- function(
    db,
    api.key = massive.api.key())
{
    if (getOption("warn") > 0) {
        stopifnot(
            is_database(db),

            is_string(api.key)
        )
    }

    active <- auction.universe(db)
    logr_debug("active auction universe %s", comma_sep(nrow(active)))
    inactive <- massive.fetch.paginated(
        "v3/reference/tickers",
        query = list(market = "stocks", active = "false", limit = 1000),
        api.key = api.key
    )
    rows <- lapply(inactive, function(r)
    {
        data.frame(
            ticker           = r$ticker %||% NA_character_,
            type             = r$type %||% NA_character_,
            primary_exchange = r$primary_exchange %||% NA_character_,
            stringsAsFactors = FALSE
        )
    })
    inv <- if (length(rows)) do.call(rbind, rows) else active[0, ]
    inv <- inv[
        !is.na(inv$ticker) &
        inv$type %in% auction.types &
        inv$primary_exchange %in% auction.listing.mics,
    ]
    logr_debug("inactive auction-type names %s", comma_sep(nrow(inv)))
    all <- rbind(active[, c("ticker", "type", "primary_exchange")], inv)
    all <- all[!duplicated(all$ticker), ]
    return(all)
}

auction.write_universe <- function(
    df, path,
    exch.map = auction.exch.fallback)
{
    if (getOption("warn") > 0) {
        stopifnot(
            is.data.frame(df),

            is_string(path)
        )
    }

    df$listing_ex_id <- vapply(
        as.character(df$primary_exchange),
        function(x) auction.listing_ex_id(x, exch.map),
        integer(1)
    )
    dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
    write.csv(df[, c("ticker", "type", "primary_exchange", "listing_ex_id")],
              path, row.names = FALSE)
    return(invisible(path))
}

## Half days: calendar.half_day if readable, else massive.holidays
## (status = early-close), else empty.
auction.half_days <- function(
    db,
    from = "2016-01-01",
    to   = "2099-12-31")
{
    if (getOption("warn") > 0) {
        stopifnot(is_database(db))
    }

    dates <- character()
    got <- try(
        DBI::dbGetQuery(
            db,
            paste(
                "SELECT Date AS date FROM calendar.half_day",
                "WHERE Date >= ? AND Date <= ?"
            ),
            params = list(as.character(from), as.character(to))
        ),
        silent = TRUE
    )
    if (!inherits(got, "try-error") && is.data.frame(got)) {
        dates <- c(dates, as.character(got$date))
    }
    got2 <- try(
        DBI::dbGetQuery(
            db,
            paste(
                "SELECT date FROM holidays",
                "WHERE status = 'early-close' AND date >= ? AND date <= ?"
            ),
            params = list(as.character(from), as.character(to))
        ),
        silent = TRUE
    )
    if (!inherits(got2, "try-error") && is.data.frame(got2)) {
        dates <- c(dates, as.character(got2$date))
    }
    return(sort(unique(dates[nzchar(dates) & !is.na(dates)])))
}

auction.closed_days <- function(db, from, to)
{
    if (getOption("warn") > 0) {
        stopifnot(is_database(db))
    }

    dates <- character()
    got <- try(
        DBI::dbGetQuery(
            db,
            paste(
                "SELECT Date AS date FROM calendar.holiday",
                "WHERE Date >= ? AND Date <= ?"
            ),
            params = list(as.character(from), as.character(to))
        ),
        silent = TRUE
    )
    if (!inherits(got, "try-error") && is.data.frame(got)) {
        dates <- c(dates, as.character(got$date))
    }
    got2 <- try(
        DBI::dbGetQuery(
            db,
            paste(
                "SELECT date FROM holidays",
                "WHERE status = 'closed' AND date >= ? AND date <= ?"
            ),
            params = list(as.character(from), as.character(to))
        ),
        silent = TRUE
    )
    if (!inherits(got2, "try-error") && is.data.frame(got2)) {
        dates <- c(dates, as.character(got2$date))
    }
    return(sort(unique(dates[nzchar(dates) & !is.na(dates)])))
}

auction.trading_days <- function(from, to, db)
{
    if (getOption("warn") > 0) {
        stopifnot(is_database(db))
    }

    from <- as.Date(from)
    to <- as.Date(to)
    if (is.na(from) || is.na(to) || to < from) {
        stop("bad date range ", from, " .. ", to)
    }
    days <- seq(from, to, by = "day")
    days <- days[as.integer(format(days, "%u")) <= 5L]
    closed <- auction.closed_days(db, from, to)
    days <- days[!(as.character(days) %in% closed)]
    return(as.character(days))
}

auction.close_bell <- function(date, half.days)
{
    if (getOption("warn") > 0) {
        stopifnot(
            length(date) == 1,

            !is.na(date)
        )
    }

    if (as.character(date) %in% as.character(half.days)) {
        return("13:00:00")
    }
    return("16:00:00")
}

## ---- picker ------------------------------------------------------------

auction.pick_largest <- function(hits)
{
    if (getOption("warn") > 0) {
        stopifnot(is.list(hits))
    }

    if (!length(hits)) return(NULL)
    sz <- vapply(hits, function(r)
    {
        x <- as.numeric(r$size %||% 0)
        if (is.finite(x)) x else 0
    }, numeric(1))
    return(hits[[which.max(sz)]])
}

auction.pick_cross <- function(trades, listing.ex.id, primary, fallback, tag, fb.tag)
{
    if (getOption("warn") > 0) {
        stopifnot(
            is.list(trades),

            length(listing.ex.id) == 1,

            length(primary) == 1,
            length(fallback) == 1,

            is_string(tag),
            is_string(fb.tag)
        )
    }

    empty <- list(chosen = NULL, how = NA_character_)

    pick <- function(code, label)
    {
        hits <- Filter(function(r) auction.has_cond(r, code), trades)
        if (!length(hits)) return(NULL)
        listed <- list()
        if (is.finite(listing.ex.id)) {
            listed <- Filter(
                function(r)
                {
                    isTRUE(
                        as.integer(r$exchange %||% NA) ==
                            as.integer(listing.ex.id)
                    )
                },
                hits
            )
        }
        if (length(listed)) {
            how <- if (length(listed) == 1L) {
                paste0("sole_listing_ex_", label)
            } else {
                paste0("largest_listing_ex_", label)
            }
            return(list(chosen = auction.pick_largest(listed), how = how))
        }
        how <- if (length(hits) == 1L) {
            paste0("only_any_ex_", label)
        } else {
            paste0("largest_any_ex_", label)
        }
        return(list(chosen = auction.pick_largest(hits), how = how))
    }

    rec <- pick(primary, tag)
    if (!is.null(rec)) return(rec)
    rec <- pick(fallback, fb.tag)
    if (!is.null(rec)) return(rec)
    return(empty)
}

## ---- one name-day via REST --------------------------------------------
## TRUE when trade r is inside [t0.ns, t1.ns) and carries code1 or code2.
auction.in_window <- function(r, t0.ns, t1.ns, code1, code2)
{
    if (getOption("warn") > 0) {
        stopifnot(is.list(r))
    }

    t <- auction.sip(r)
    if (!is.finite(t) || t < t0.ns || t >= t1.ns) {
        return(FALSE)
    }
    return(auction.has_cond(r, code1) || auction.has_cond(r, code2))
}

## How a side was picked, or why it is missing.
auction.cross_how <- function(chosen, picked.how, no.trades, missing.how)
{
    if (getOption("warn") > 0) {
        stopifnot(is.null(chosen) || is.list(chosen))
    }

    if (!is.null(chosen)) {
        return(picked.how)
    }
    if (no.trades) {
        return("no_massive_trades")
    }
    return(missing.how)
}

## Price, size, time, exchange, and conditions of a chosen print, or NA.
auction.pack_cross <- function(ch)
{
    if (getOption("warn") > 0) {
        stopifnot(is.null(ch) || is.list(ch))
    }

    if (is.null(ch)) {
        return(list(px = NA_real_, sz = NA_real_, t = NA_character_,
                    ex = NA_integer_, cond = NA_character_))
    }
    return(list(
        px   = as.numeric(ch$price %||% NA_real_),
        sz   = as.numeric(ch$size %||% NA_real_),
        t    = auction.fmt_ts(auction.sip(ch)),
        ex   = as.integer(ch$exchange %||% NA_integer_),
        cond = auction.conds_of(ch)
    ))
}

auction.fetch_one <- function(
    ticker, date, listing.ex,
    listing.ex.id = NA,
    half.days     = character(),
    exch.map      = auction.exch.fallback)
{
    if (getOption("warn") > 0) {
        stopifnot(
            is.character(ticker), length(ticker) == 1,
            length(date) == 1, !is.na(date)
        )
    }
    if (!is.finite(as.integer(listing.ex.id))) {
        listing.ex.id <- auction.listing_ex_id(listing.ex, exch.map)
    }
    t.open0 <- auction.et_ns(date, "09:30:00")
    t.open1 <- auction.et_ns(date, "09:45:00")
    close.bell <- auction.close_bell(date, half.days)
    t.close0 <- auction.et_ns(date, close.bell)
    t.close1 <- auction.et_ns(date, auction.add_hms(close.bell, 15L))

    keep.open <- function(r)
    {
        return(auction.in_window(
            r, t.open0, t.open1, COND_OPEN_TRADE, COND_OPENING_PRINTS
        ))
    }

    keep.close <- function(r)
    {
        return(auction.in_window(
            r, t.close0, t.close1, COND_CLOSE_PRINT, COND_CLOSE_TRADE
        ))
    }

    open.win <- auction.fetch_trades(ticker, t.open0, t.open1, keep.open, "open")
    Sys.sleep(auction.pace.s())
    close.win <- auction.fetch_trades(ticker, t.close0, t.close1, keep.close, "close")

    ox <- auction.pick_cross(
        open.win$trades, listing.ex.id,
        COND_OPEN_TRADE, COND_OPENING_PRINTS, "cond17", "cond25"
    )
    cx <- auction.pick_cross(
        close.win$trades, listing.ex.id,
        COND_CLOSE_PRINT, COND_CLOSE_TRADE, "cond8", "cond19"
    )

    no.trades <- isTRUE(open.win$n.seen == 0) && isTRUE(close.win$n.seen == 0)
    no.open <- is.null(ox$chosen)
    no.close <- is.null(cx$chosen)
    open.how <- auction.cross_how(ox$chosen, ox$how, no.trades, "no_auction")
    close.how <- auction.cross_how(cx$chosen, cx$how, no.trades, "no_close_auction")

    o <- auction.pack_cross(ox$chosen)
    c <- auction.pack_cross(cx$chosen)

    return(data.frame(
        date              = as.character(date),
        ticker            = ticker,
        listing_ex        = as.character(listing.ex %||% NA_character_),
        listing_ex_id     = as.integer(listing.ex.id),
        open_px           = o$px,
        open_sz           = o$sz,
        open_t            = o$t,
        open_ex           = o$ex,
        open_cond         = o$cond,
        open_how          = open.how,
        close_px          = c$px,
        close_sz          = c$sz,
        close_t           = c$t,
        close_ex          = c$ex,
        close_cond        = c$cond,
        close_how         = close.how,
        no_auction_open   = as.integer(no.open && !no.trades),
        no_auction_close  = as.integer(no.close && !no.trades),
        no_massive_trades = as.integer(no.trades),
        source            = "rest",
        stringsAsFactors  = FALSE
    ))
}

## ---- upsert -----------------------------------------------------------

auction.empty_df <- function()
{
    return(data.frame(
        date = character(), ticker = character(), listing_ex = character(),
        listing_ex_id = integer(),
        open_px = numeric(), open_sz = numeric(), open_t = character(),
        open_ex = integer(), open_cond = character(), open_how = character(),
        close_px = numeric(), close_sz = numeric(), close_t = character(),
        close_ex = integer(), close_cond = character(), close_how = character(),
        no_auction_open = integer(), no_auction_close = integer(),
        no_massive_trades = integer(), source = character(),
        stringsAsFactors = FALSE
    ))
}

auction.coerce_df <- function(df)
{
    if (getOption("warn") > 0) {
        stopifnot(is.data.frame(df))
    }

    if (nrow(df) == 0) return(auction.empty_df())
    n <- nrow(df)

    getv <- function(name)
    {
        return(if (name %in% names(df)) df[[name]] else rep(NA, n))
    }

    as_chr <- function(x)
    {
        x <- as.character(x)
        if (length(x) != n) length(x) <- n
        x[!nzchar(x) | x %in% c("NA", "NaN", "None", "null")] <- NA_character_
        return(x)
    }

    as_num <- function(x)
    {
        x <- suppressWarnings(as.numeric(x))
        if (length(x) != n) length(x) <- n
        return(x)
    }

    as_int <- function(x)
    {
        x <- suppressWarnings(as.integer(x))
        if (length(x) != n) length(x) <- n
        return(x)
    }

    as_flag <- function(x)
    {
        if (is.logical(x)) {
            x <- as.integer(x)
        } else if (is.character(x)) {
            x <- as.integer(toupper(x) %in% c("1", "T", "TRUE"))
        } else {
            x <- as.integer(x)
        }
        if (length(x) != n) length(x) <- n
        x[is.na(x)] <- 0L
        return(x)
    }

    now <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
    out <- data.frame(
        date              = as_chr(getv("date")),
        ticker            = as.character(getv("ticker")),  ## NA is a real ticker
        listing_ex        = as_chr(getv("listing_ex")),
        listing_ex_id     = as_int(getv("listing_ex_id")),
        open_px           = as_num(getv("open_px")),
        open_sz           = as_num(getv("open_sz")),
        open_t            = as_chr(getv("open_t")),
        open_ex           = as_int(getv("open_ex")),
        open_cond         = as_chr(getv("open_cond")),
        open_how          = as_chr(getv("open_how")),
        close_px          = as_num(getv("close_px")),
        close_sz          = as_num(getv("close_sz")),
        close_t           = as_chr(getv("close_t")),
        close_ex          = as_int(getv("close_ex")),
        close_cond        = as_chr(getv("close_cond")),
        close_how         = as_chr(getv("close_how")),
        no_auction_open   = as_flag(getv("no_auction_open")),
        no_auction_close  = as_flag(getv("no_auction_close")),
        no_massive_trades = as_flag(getv("no_massive_trades")),
        source            = as_chr(getv("source")),
        created_at        = now,
        updated_at        = now,
        stringsAsFactors  = FALSE
    )
    missing.key <- is.na(out$date) | is.na(out$ticker) | is.na(out$source) |
        !nzchar(out$source)
    if (any(missing.key)) {
        stop("auction.coerce_df: date, ticker, and source are required")
    }
    return(out)
}

## TRUE when a MariaDB/MySQL error is a deadlock (errno 1213).
## RMariaDB prepared statements format the error as "message [errno]".
## The simple query path is "Error executing query: <message>" with no errno.
auction.is_deadlock <- function(e)
{
    if (is.null(e)) return(FALSE)
    cond <- attr(e, "condition", exact = TRUE)
    if (inherits(cond, "condition")) {
        msg <- conditionMessage(cond)
    } else if (inherits(e, "condition")) {
        msg <- conditionMessage(e)
    } else {
        msg <- paste(as.character(e), collapse = " ")
    }
    return(grepl("\\[1213\\]", msg) ||
        grepl("Deadlock found when trying to get lock", msg, fixed = TRUE))
}

## Full jitter in [0, cap] so parallel fill-auctions workers do not
## retry in lockstep (Marc Brooker, "Exponential Backoff And Jitter",
## AWS Architecture Blog, 2015).  cap <= 0 sleeps 0.
auction.deadlock_wait <- function(cap)
{
    if (getOption("warn") > 0) {
        stopifnot(length(cap) == 1)
    }

    cap <- as.numeric(cap)[1]
    if (!is.finite(cap) || cap <= 0) return(0)
    return(runif(1L, 0, cap))
}

## Run fn() up to retry.max times.  Retry only a deadlock 1213, with
## short backoff (0.2, 0.4, 0.8, 1.6s) and full jitter.  Any other
## error fails immediately.
auction.with_deadlock_retry <- function(
    fn,
    retry.max = 5L,
    backoff   = c(0.2, 0.4, 0.8, 1.6))
{
    if (getOption("warn") > 0) {
        stopifnot(
            is.function(fn),

            is_positive_int(retry.max),

            is.numeric(backoff)
        )
    }

    last.err <- NULL
    for (attempt in seq_len(retry.max)) {
        err <- NULL
        result <- tryCatch(
            fn(),
            error = function(e)
            {
                err <<- e
                invisible(NULL)
            }
        )
        if (is.null(err)) {
            return(result)
        }
        if (!auction.is_deadlock(err)) {
            stop(err)
        }
        last.err <- err
        if (attempt < retry.max) {
            logr_warn(
                "auction.upsert deadlock 1213 on try %s/%s; retrying",
                attempt, retry.max
            )
            Sys.sleep(auction.deadlock_wait(backoff[min(attempt, length(backoff))]))
        }
    }
    stop(
        sprintf(
            "auction.upsert failed after %s tries: %s",
            retry.max, conditionMessage(last.err)
        ),
        call. = FALSE
    )
}

## Insert new rows, or replace a row that already has the same source.
## Other sources are left alone unless overwrite is TRUE.
## A MySQL deadlock 1213 is retried up to 5 times with short backoff
## and full jitter.
auction.upsert <- function(db, df, overwrite = FALSE)
{
    if (getOption("warn") > 0) {
        stopifnot(
            is_database(db),

            is.data.frame(df),

            is_switch(overwrite)
        )
    }

    df <- auction.coerce_df(df)
    if (nrow(df) == 0) return(0L)
    cols <- names(df)

    auction.with_deadlock_retry(function()
    {
        DBI::dbWithTransaction(db, {
            DBI::dbExecute(db, "DROP TEMPORARY TABLE IF EXISTS auction_cross_stage")
            DBI::dbExecute(
                db,
                "CREATE TEMPORARY TABLE auction_cross_stage LIKE auction_cross"
            )
            DBI::dbWriteTable(
                db, name = "auction_cross_stage", value = df,
                append = TRUE, row.names = FALSE
            )
            if (isTRUE(overwrite)) {
                DBI::dbExecute(
                    db,
                    paste(
                        "INSERT INTO auction_cross SELECT * FROM auction_cross_stage",
                        "ON DUPLICATE KEY UPDATE",
                        paste(
                            sprintf("%s = VALUES(%s)",
                                    setdiff(cols, c("date", "ticker", "created_at")),
                                    setdiff(cols, c("date", "ticker", "created_at"))),
                            collapse = ", "
                        ),
                        ", created_at = auction_cross.created_at"
                    )
                )
            } else {
                ## New keys, or the existing row has the same source.
                DBI::dbExecute(
                    db,
                    paste(
                        "INSERT INTO auction_cross",
                        "SELECT s.* FROM auction_cross_stage s",
                        "LEFT JOIN auction_cross e",
                        "  ON e.date = s.date AND e.ticker = s.ticker",
                        "WHERE e.ticker IS NULL OR e.source = s.source",
                        "ON DUPLICATE KEY UPDATE",
                        paste(
                            sprintf("%s = VALUES(%s)",
                                    setdiff(cols, c("date", "ticker", "created_at")),
                                    setdiff(cols, c("date", "ticker", "created_at"))),
                            collapse = ", "
                        ),
                        ", created_at = auction_cross.created_at"
                    )
                )
            }
            DBI::dbExecute(db, "DROP TEMPORARY TABLE IF EXISTS auction_cross_stage")
        })
    })
    return(nrow(df))
}

auction.record_loaded <- function(
    db, date, source, status,
    nrows = NA_integer_,
    error = NA_character_)
{
    if (getOption("warn") > 0) {
        stopifnot(
            is_database(db),

            length(date) == 1,
            !is.na(date),

            is_string(source),

            is_string(status)
        )
    }

    if (is.null(nrows)) nrows <- NA_integer_
    if (is.null(error)) error <- NA_character_
    if (! is.na(error)) error <- auction.redact(error)
    DBI::dbExecute(
        db,
        paste(
            "REPLACE INTO auction_loaded",
            "(date, source, status, nrows, error, fetched_at)",
            "VALUES (?, ?, ?, ?, ?, ?)"
        ),
        params = list(
            as.character(date),
            source,
            status,
            nrows,
            error,
            format(Sys.time(), "%Y-%m-%d %H:%M:%S")
        )
    )
    return(invisible(NULL))
}

auction.already_loaded <- function(db, date, source)
{
    if (getOption("warn") > 0) {
        stopifnot(
            is_database(db),

            length(date) == 1,
            !is.na(date),

            is_string(source)
        )
    }

    got <- DBI::dbGetQuery(
        db,
        paste(
            "SELECT status FROM auction_loaded",
            "WHERE date = ? AND source = ? AND status = 'ok'"
        ),
        params = list(as.character(date), source)
    )
    return(nrow(got) > 0)
}

## S3 child environment: point the official AWS client at ~/.massive.s3,
## profile default, and do not print the file.  Endpoint is passed on
## the aws command line, not here.
auction.s3_env <- function(cred.file = path.expand("~/.massive.s3"))
{
    if (getOption("warn") > 0) {
        stopifnot(is_string(cred.file))
    }

    return(c(
        AWS_SHARED_CREDENTIALS_FILE = cred.file,
        AWS_PROFILE                 = "default",
        AWS_DEFAULT_REGION          = "us-east-1",
        AWS_EC2_METADATA_DISABLED   = "true"
    ))
}

## TRUE for a production database host: any host whose name starts with
## "prod", plus any host listed in MASSIVE_FORBIDDEN_HOSTS (comma-separated,
## matched exactly, e.g. a production server's IP address).
auction.is_production_host <- function(h)
{
    h <- as.character(h %||% "")
    extra <- Sys.getenv("MASSIVE_FORBIDDEN_HOSTS", "")
    extra <- trimws(strsplit(extra, ",", fixed = TRUE)[[1]])
    extra <- extra[nzchar(extra)]
    return(grepl("^prod", h) || h %in% extra)
}

## Connect to MariaDB.  Default is the local socket of the backfill
## instance, not ~/.my.cnf (on a shared home that file points at the
## production database).
## Refuses a production hostname unless allow.production is TRUE.
auction.connect <- function(
    host             = NULL,
    unix.socket      = NULL,
    user             = NULL,
    default.file     = NULL,
    dbname           = "massive",
    allow.production = FALSE)
{
    if (getOption("warn") > 0) {
        stopifnot(
            is.null(host) || is.character(host),

            is.null(unix.socket) || is.character(unix.socket),

            is_string(dbname)
        )
    }

    if ((is.null(host) || !nzchar(host)) &&
        (is.null(unix.socket) || !nzchar(unix.socket))) {
        unix.socket <- "/var/lib/mysql/mysql.sock"
    }
    if (!is.null(host) && !nzchar(host)) host <- NULL
    if (!is.null(unix.socket) && !nzchar(unix.socket)) unix.socket <- NULL
    if (!is.null(user) && !nzchar(user)) user <- NULL
    if (!is.null(default.file) && !nzchar(default.file)) default.file <- NULL

    if (!isTRUE(allow.production) && !is.null(host) && auction.is_production_host(host)) {
        stop(
            "refusing to use production database: host is ", host,
            ". load-auction-flatfiles writes to the local MySQL of the backfill ",
            "instance. Use load-auction-dump to load its dump into the main database.",
            call. = FALSE
        )
    }

    open <- function(name)
    {
        args <- list(drv = RMariaDB::MariaDB(), bigint = "numeric")
        if (!is.null(name) && nzchar(name)) args$dbname <- name
        if (!is.null(unix.socket)) args$unix.socket <- unix.socket
        if (!is.null(host)) args$host <- host
        if (!is.null(user)) args$user <- user
        if (!is.null(default.file)) args$default.file <- path.expand(default.file)
        return(do.call(DBI::dbConnect, args))
    }

    db <- try(open(dbname), silent = TRUE)
    if (inherits(db, "try-error")) {
        first.err <- db
        bootstrap <- try(open(NULL), silent = TRUE)
        if (inherits(bootstrap, "try-error")) stop(first.err)
        tryCatch(
            {
                DBI::dbExecute(bootstrap, "CREATE DATABASE IF NOT EXISTS massive")
            },
            finally = try(DBI::dbDisconnect(bootstrap), silent = TRUE)
        )
        db <- open(dbname)
    }
    h <- DBI::dbGetQuery(db, "SELECT @@hostname AS h")$h
    if (!isTRUE(allow.production) && auction.is_production_host(h)) {
        DBI::dbDisconnect(db)
        stop(
            "refusing to use production database: connected host is ", h,
            ". load-auction-flatfiles writes to the local MySQL of the backfill ",
            "instance. Use load-auction-dump to load its dump into the main database.",
            call. = FALSE
        )
    }
    how <- if (!is.null(unix.socket) && is.null(host)) {
        unix.socket
    } else {
        host %||% "defaults"
    }
    logr_debug("connected to %s via %s", h, how)
    return(db)
}

auction.ensure_schema <- function(db, schema.file)
{
    if (getOption("warn") > 0) {
        stopifnot(
            is_database(db),

            is_string(schema.file)
        )
    }

    if (!file.exists(schema.file)) stop("missing schema ", schema.file)
    sql <- paste(readLines(schema.file, warn = FALSE), collapse = "\n")
    sql <- gsub("(?m)^[ \t]*--.*$", "", sql, perl = TRUE)
    parts <- strsplit(sql, ";", fixed = TRUE)[[1]]
    for (stmt in parts) {
        stmt <- trimws(stmt)
        if (!nzchar(stmt)) next
        if (grepl("^USE\\s", stmt, ignore.case = TRUE)) next
        DBI::dbExecute(db, stmt)
    }
    return(invisible(NULL))
}

auction.mysql_args <- function(
    unix.socket  = NULL,
    host         = NULL,
    user         = NULL,
    default.file = NULL)
{
    if (getOption("warn") > 0) {
        stopifnot(
            is.null(unix.socket) || is.character(unix.socket),

            is.null(host) || is.character(host)
        )
    }

    args <- character()
    if (!is.null(unix.socket) && nzchar(unix.socket)) {
        args <- c(args, "-S", unix.socket)
    }
    if (!is.null(host) && nzchar(host)) {
        args <- c(args, "-h", host)
    }
    if (!is.null(user) && nzchar(user)) {
        args <- c(args, "-u", user)
    }
    if (!is.null(default.file) && nzchar(default.file)) {
        args <- c(args, sprintf("--defaults-file=%s", path.expand(default.file)))
    }
    return(args)
}

## Dump auction_cross and flatfile rows of auction_loaded with
## INSERT IGNORE, gzipped, plus a row-count manifest.  Never prints
## credentials.  Does not pass a password on the command line.
auction.write_dump <- function(
    db, dump.file, manifest.file,
    unix.socket  = NULL,
    host         = NULL,
    user         = NULL,
    default.file = NULL)
{
    if (getOption("warn") > 0) {
        stopifnot(
            is_database(db),

            is_string(dump.file),

            is_string(manifest.file)
        )
    }

    dump.file <- path.expand(dump.file)
    manifest.file <- path.expand(manifest.file)
    dir.create(dirname(dump.file), recursive = TRUE, showWarnings = FALSE)
    mysqldump <- Sys.which("mysqldump")
    if (!nzchar(mysqldump)) stop("mysqldump not found in PATH")
    gzip.bin <- Sys.which("gzip")
    if (!nzchar(gzip.bin)) stop("gzip not found in PATH")

    stats <- auction.dump_stats(db)
    n.cross <- stats$n.cross
    n.flat  <- stats$n.flat
    n.ok    <- stats$n.ok

    conn <- auction.mysql_args(unix.socket, host, user, default.file)
    flags <- c(
        "--insert-ignore", "--no-create-info", "--single-transaction",
        "--skip-triggers", "--skip-comments", "--compact"
    )
    cmd <- paste(
        "set -o pipefail;",
        shQuote(mysqldump), paste(shQuote(conn), collapse = " "),
        paste(flags, collapse = " "),
        "massive auction_cross",
        ";",
        shQuote(mysqldump), paste(shQuote(conn), collapse = " "),
        paste(flags, collapse = " "),
        "--where=source='flatfile'",
        "massive auction_loaded",
        "|", shQuote(gzip.bin), "-c >", shQuote(dump.file)
    )
    logr_debug("dump %s", dump.file)
    status <- system(paste("bash -c", shQuote(cmd)))
    if (status != 0) {
        stop("mysqldump failed with exit ", status, call. = FALSE)
    }
    if (!file.exists(dump.file) || file.info(dump.file)$size <= 0) {
        stop("dump file missing or empty: ", dump.file)
    }

    auction.write_manifest(manifest.file, dump.file, stats)
    logr_info(
        "dump ok rows=%s flatfile=%s ok_days=%s bytes=%s",
        comma_sep(n.cross), comma_sep(n.flat), comma_sep(n.ok),
        comma_sep(file.info(dump.file)$size)
    )
    return(invisible(list(
        dump = dump.file, manifest = manifest.file,
        n.cross = n.cross, n.flat = n.flat, n.ok = n.ok
    )))
}

## Row counts, date range, and host that go into the dump manifest.
auction.dump_stats <- function(db)
{
    if (getOption("warn") > 0) {
        stopifnot(is_database(db))
    }

    n.cross <- DBI::dbGetQuery(db, "SELECT COUNT(*) AS n FROM auction_cross")$n
    n.flat <- DBI::dbGetQuery(
        db, "SELECT COUNT(*) AS n FROM auction_cross WHERE source = 'flatfile'"
    )$n
    rng <- DBI::dbGetQuery(
        db,
        "SELECT MIN(date) AS min_d, MAX(date) AS max_d FROM auction_cross"
    )
    n.ok <- DBI::dbGetQuery(
        db,
        paste(
            "SELECT COUNT(*) AS n FROM auction_loaded",
            "WHERE source = 'flatfile' AND status = 'ok'"
        )
    )$n
    counts <- DBI::dbGetQuery(
        db,
        "SELECT date, COUNT(*) AS n FROM auction_cross GROUP BY date ORDER BY date"
    )
    h <- DBI::dbGetQuery(db, "SELECT @@hostname AS h")$h
    return(list(
        n.cross = n.cross, n.flat = n.flat, rng = rng, n.ok = n.ok,
        counts = counts, host = h
    ))
}

## Write the row-count manifest that accompanies a dump.
auction.write_manifest <- function(manifest.file, dump.file, stats)
{
    if (getOption("warn") > 0) {
        stopifnot(
            is_string(manifest.file),

            is_string(dump.file),

            is.list(stats)
        )
    }

    n.cross <- stats$n.cross
    n.flat  <- stats$n.flat
    rng     <- stats$rng
    n.ok    <- stats$n.ok
    counts  <- stats$counts
    h       <- stats$host
    lines <- c(
        "# massive auction flatfile dump",
        sprintf("dumped_at=%s", format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z")),
        sprintf("host=%s", h),
        sprintf("dump_file=%s", dump.file),
        sprintf("auction_cross_rows=%s", n.cross),
        sprintf("auction_cross_flatfile_rows=%s", n.flat),
        sprintf("auction_cross_min_date=%s", as.character(rng$min_d)),
        sprintf("auction_cross_max_date=%s", as.character(rng$max_d)),
        sprintf("auction_loaded_flatfile_ok_days=%s", n.ok),
        sprintf("dump_bytes=%s", file.info(dump.file)$size),
        "",
        "[counts]"
    )
    if (nrow(counts)) {
        lines <- c(lines, sprintf("%s %s", as.character(counts$date), counts$n))
    }
    writeLines(lines, manifest.file)
    return(invisible(NULL))
}

auction.read_manifest <- function(path)
{
    if (getOption("warn") > 0) {
        stopifnot(is_string(path))
    }

    lines <- readLines(path, warn = FALSE)
    meta <- list()
    counts <- data.frame(date = character(), n = integer(), stringsAsFactors = FALSE)
    in.counts <- FALSE
    for (line in lines) {
        if (grepl("^\\s*#", line) || !nzchar(trimws(line))) next
        if (identical(trimws(line), "[counts]")) {
            in.counts <- TRUE
            next
        }
        if (in.counts) {
            parts <- strsplit(trimws(line), "[[:space:]]+")[[1]]
            if (length(parts) >= 2) {
                counts <- rbind(
                    counts,
                    data.frame(date = parts[1], n = as.integer(parts[2]),
                               stringsAsFactors = FALSE)
                )
            }
        } else if (grepl("=", line, fixed = TRUE)) {
            kv <- strsplit(line, "=", fixed = TRUE)[[1]]
            meta[[kv[1]]] <- paste(kv[-1], collapse = "=")
        }
    }
    return(list(meta = meta, counts = counts))
}
