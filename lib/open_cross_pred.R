### Opening-cross size predictions (trailing-20 baseline).
###
### For date D, every input is from sessions strictly before D.
### Quantiles are exp() of type-7 quantiles of log(open_sz / adv21),
### matching the 2026-11-27 10-year experiment trailing-20 baseline.
### ADV21 is as-traded volume and closeunadj * as-traded volume from
### sharadar.stocks, rolled by permaticker via extract_tickermap.
### sharadar.stocks.volume is split-adjusted (NVDA 2024-06-07: 401M; it
### traded 40M), so as-traded volume is volume * close / closeunadj.
### extract_daily is not used: it stores the current ticker on historical
### rows (ANSS appears as ANSS1) and is a narrower extract. See
### etc/schema-open-cross-pred.sql.

open_cross_pred.METHOD     <- "trail20"
open_cross_pred.TRAIL      <- 20L
open_cross_pred.MIN.Y      <- 8L
open_cross_pred.ADV.N      <- 21L
open_cross_pred.ADV.MIN    <- 10L
open_cross_pred.NOOPEN.MIN <- 5L
open_cross_pred.LOOKBACK   <- 60L

open_cross_pred.ensure_schema <- function(db, schema.file)
{
    if (getOption("warn") > 0) {
        stopifnot(
            is_database(db),

            is_string(schema.file)
        )
    }

    if (!file.exists(schema.file)) {
        stop("missing schema ", schema.file)
    }
    sql <- paste(readLines(schema.file, warn = FALSE), collapse = "\n")
    sql <- gsub("(?m)^[ \t]*--.*$", "", sql, perl = TRUE)
    parts <- strsplit(sql, ";", fixed = TRUE)[[1]]
    for (stmt in parts) {
        stmt <- trimws(stmt)
        if (!nzchar(stmt)) {
            next
        }
        if (grepl("^USE\\s", stmt, ignore.case = TRUE)) {
            next
        }
        if (grepl("^CREATE\\s+DATABASE\\b", stmt, ignore.case = TRUE)) {
            next
        }
        DBI::dbExecute(db, stmt)
    }
    return(invisible(NULL))
}

open_cross_pred.today <- function()
{
    return(as.Date(as.POSIXlt(Sys.time(), tz = "America/New_York")))
}

open_cross_pred.next_trading_day <- function(
    db,
    after = open_cross_pred.today())
{
    if (getOption("warn") > 0) {
        stopifnot(is_database(db))
    }

    after <- as.Date(after)
    days <- auction.trading_days(after + 1L, after + 21L, db)
    if (!length(days)) stop("no trading day after ", after)
    return(days[[1]])
}

open_cross_pred.lookback_start <- function(
    db, from,
    n.sessions = open_cross_pred.LOOKBACK)
{
    if (getOption("warn") > 0) {
        stopifnot(is_database(db))
    }

    from <- as.Date(from)
    days <- auction.trading_days(from - 180L, from - 1L, db)
    if (!length(days)) {
        return(as.character(from - 180L))
    }
    if (length(days) <= n.sessions) {
        return(days[[1]])
    }
    return(days[[length(days) - n.sessions + 1L]])
}

open_cross_pred.fq <- function(database, table)
{
    if (getOption("warn") > 0) {
        stopifnot(
            is_string(database),

            is_string(table)
        )
    }

    return(sprintf("`%s`.`%s`", database, table))
}

open_cross_pred.existing_dates <- function(db, database, table, from, to)
{
    if (getOption("warn") > 0) {
        stopifnot(
            is_database(db),

            is_string(database),

            is_string(table)
        )
    }

    fq <- open_cross_pred.fq(database, table)
    got <- try(
        DBI::dbGetQuery(
            db,
            paste(
                "SELECT date FROM", fq,
                "WHERE date >= ? AND date <= ?",
                "GROUP BY date"
            ),
            params = list(as.character(from), as.character(to))
        ),
        silent = TRUE
    )
    if (inherits(got, "try-error") || !is.data.frame(got)) {
        return(character())
    }
    return(as.character(got$date))
}

open_cross_pred.table_exists <- function(db, database, table)
{
    if (getOption("warn") > 0) {
        stopifnot(
            is_database(db),

            is_string(database),

            is_string(table)
        )
    }

    got <- DBI::dbGetQuery(
        db,
        paste(
            "SELECT COUNT(*) AS n FROM information_schema.tables",
            "WHERE table_schema = ? AND table_name = ?"
        ),
        params = list(database, table)
    )
    return(isTRUE(got$n[1] > 0))
}

open_cross_pred.pull_auctions <- function(db, from, to)
{
    if (getOption("warn") > 0) {
        stopifnot(is_database(db))
    }

    ## DATE_FORMAT avoids RMariaDB returning DATE as UTC POSIXct, which
    ## as.Date() would shift back a day in America/New_York.
    return(DBI::dbGetQuery(
        db,
        paste(
            "SELECT DATE_FORMAT(date, '%Y-%m-%d') AS date, ticker,",
            "       open_sz, no_auction_open, no_massive_trades, source",
            "  FROM massive.auction_cross",
            " WHERE date >= ? AND date <= ?",
            " ORDER BY ticker, date"
        ),
        params = list(as.character(from), as.character(to))
    ))
}
open_cross_pred.pull_tickermap <- function(db)
{
    if (getOption("warn") > 0) {
        stopifnot(is_database(db))
    }

    return(DBI::dbGetQuery(
        db,
        paste(
            "SELECT ticker,",
            "       DATE_FORMAT(d0, '%Y-%m-%d') AS d0,",
            "       DATE_FORMAT(d1, '%Y-%m-%d') AS d1,",
            "       permaticker, curticker",
            "  FROM sharadar.extract_tickermap"
        )
    ))
}

## Full SEP daily prices. extract_daily stores the current ticker on
## historical rows (ANSS is ANSS1, PASG is RMTX), so a raw ticker join
## misses renamed and delisted names. stocks keeps the contemporaneous
## ticker; permaticker comes from extract_tickermap (date in d0..d1).
open_cross_pred.pull_sharadar <- function(db, from, to)
{
    if (getOption("warn") > 0) {
        stopifnot(is_database(db))
    }

    return(DBI::dbGetQuery(
        db,
        paste(
            "SELECT DATE_FORMAT(s.date, '%Y-%m-%d') AS date, s.ticker,",
            "       tm.permaticker, s.volume, s.close, s.closeunadj",
            "  FROM sharadar.stocks s",
            "  LEFT JOIN sharadar.extract_tickermap tm",
            "    ON tm.ticker = s.ticker",
            "   AND s.date >= tm.d0 AND s.date <= tm.d1",
            " WHERE s.date >= ? AND s.date <= ?",
            " ORDER BY tm.permaticker, s.ticker, s.date"
        ),
        params = list(as.character(from), as.character(to))
    ))
}

## Massive ticker -> Sharadar stocks ticker. Exact match first; then
## '.' -> '-' for unmatched names (unused for class shares like BRK.B,
## which already match Sharadar exactly).
open_cross_pred.map_join_ticker <- function(ac.tickers, sh.tickers)
{
    if (getOption("warn") > 0) {
        stopifnot(
            is.atomic(ac.tickers),

            is.atomic(sh.tickers)
        )
    }

    ac.tickers <- unique(as.character(ac.tickers))
    ac.tickers <- ac.tickers[nzchar(ac.tickers) & !is.na(ac.tickers)]
    sh.set <- unique(as.character(sh.tickers))
    sh.set <- sh.set[nzchar(sh.set) & !is.na(sh.set)]
    out <- rep(NA_character_, length(ac.tickers))
    names(out) <- ac.tickers
    exact <- ac.tickers %in% sh.set
    out[exact] <- ac.tickers[exact]
    need <- !exact
    if (any(need)) {
        alt <- chartr(".", "-", ac.tickers[need])
        hit <- alt %in% sh.set
        out[need][hit] <- alt[hit]
    }
    return(out)
}

## Date-aware Massive ticker -> Sharadar permaticker via extract_tickermap.
## Tries the raw ticker, then '.' -> '-'. Overlapping map rows should not
## happen; the first surviving row is kept.
open_cross_pred.map_permaticker <- function(tickers, dates, tm)
{
    if (getOption("warn") > 0) {
        stopifnot(
            is.atomic(tickers),

            length(dates) == length(tickers),

            is.null(tm) || is.data.frame(tm)
        )
    }

    n <- length(tickers)
    out <- rep(NA_real_, n)
    if (n == 0L || is.null(tm) || !nrow(tm)) return(out)
    tickers <- as.character(tickers)
    tickers[is.na(tickers)] <- "NA"
    dates <- as.Date(dates)
    tm <- data.frame(
        ticker = as.character(tm$ticker),
        d0 = as.Date(tm$d0),
        d1 = as.Date(tm$d1),
        permaticker = as.numeric(tm$permaticker),
        stringsAsFactors = FALSE
    )
    u <- unique(data.frame(ticker = tickers, date = dates, stringsAsFactors = FALSE))
    ## Exact first.
    ex <- merge(u, tm, by = "ticker")
    if (nrow(ex)) {
        in.range <- ex$date >= ex$d0 & ex$date <= ex$d1 &
            is.finite(ex$permaticker)
        ex <- ex[in.range, , drop = FALSE]
        ex <- ex[!duplicated(paste(ex$ticker, ex$date, sep = "\t")), , drop = FALSE]
    }
    key.u <- paste(u$ticker, as.character(u$date), sep = "\t")
    perm <- rep(NA_real_, nrow(u))
    if (nrow(ex)) {
        ex.key <- paste(ex$ticker, as.character(ex$date), sep = "\t")
        perm[match(ex.key, key.u)] <- ex$permaticker
    }
    need <- is.na(perm)
    if (any(need)) {
        u2 <- u[need, , drop = FALSE]
        u2$alt <- chartr(".", "-", u2$ticker)
        hy <- merge(u2, tm, by.x = "alt", by.y = "ticker")
        if (nrow(hy)) {
            keep <- hy$date >= hy$d0 & hy$date <= hy$d1 & is.finite(hy$permaticker)
            hy <- hy[keep, , drop = FALSE]
            hy <- hy[!duplicated(paste(hy$ticker, hy$date, sep = "\t")), , drop = FALSE]
            if (nrow(hy)) {
                idx <- match(paste(hy$ticker, as.character(hy$date), sep = "\t"), key.u)
                perm[idx] <- hy$permaticker
            }
        }
    }
    out[match(paste(tickers, as.character(dates), sep = "\t"), key.u)] <- perm
    return(out)
}

open_cross_pred.roll_mean_prior <- function(x, width, min.obs)
{
    if (getOption("warn") > 0) {
        stopifnot(
            is.numeric(x),

            is_positive_int(width)
        )
    }

    n <- length(x)
    out <- rep(NA_real_, n)
    if (n < 2L) return(out)
    cx <- c(0, cumsum(ifelse(is.finite(x), x, 0)))
    cn <- c(0, cumsum(as.integer(is.finite(x))))
    for (i in seq_len(n)) {
        hi <- i - 1L
        if (hi < 1L) next
        lo <- max(1L, i - width)
        k <- cn[hi + 1L] - cn[lo]
        if (k < min.obs) next
        out[i] <- (cx[hi + 1L] - cx[lo]) / k
    }
    return(out)
}

open_cross_pred.roll_count_prior <- function(ok, width)
{
    if (getOption("warn") > 0) {
        stopifnot(
            is.logical(ok),

            is_positive_int(width)
        )
    }

    n <- length(ok)
    out <- integer(n)
    if (n < 2L) return(out)
    cn <- c(0L, cumsum(as.integer(ok)))
    for (i in seq_len(n)) {
        hi <- i - 1L
        if (hi < 1L) next
        lo <- max(1L, i - width)
        out[i] <- cn[hi + 1L] - cn[lo]
    }
    return(out)
}

open_cross_pred.roll_q_prior <- function(y, p, width, min.obs)
{
    if (getOption("warn") > 0) {
        stopifnot(
            is.numeric(y),

            is_positive_int(width)
        )
    }

    n <- length(y)
    out <- rep(NA_real_, n)
    if (n < 2L) return(out)
    for (i in seq_len(n)) {
        lo <- max(1L, i - width)
        hi <- i - 1L
        if (hi < lo) next
        w <- y[lo:hi]
        w <- w[is.finite(w)]
        if (length(w) < min.obs) next
        out[i] <- as.numeric(stats::quantile(w, probs = p, names = FALSE, type = 7L))
    }
    return(out)
}

## Run a prior-window function on a vector already sorted by group, date.
open_cross_pred.by_group <- function(group, fun)
{
    if (getOption("warn") > 0) {
        stopifnot(is.function(fun))
    }

    n <- length(group)
    if (n == 0L) return(fun(integer(), 0L, 0L))
    starts <- c(1L, which(group[-1L] != group[-n]) + 1L)
    ends <- c(starts[-1L] - 1L, n)
    return(fun(starts, ends, n))
}

open_cross_pred.adv21 <- function(sh)
{
    if (getOption("warn") > 0) {
        stopifnot(is.data.frame(sh))
    }

    if (!nrow(sh)) {
        return(data.frame(
            date = as.Date(character()),
            ticker = character(),
            permaticker = numeric(),
            adv21_shares = numeric(),
            adv21_dollars = numeric(),
            stringsAsFactors = FALSE
        ))
    }
    sh$date <- as.Date(sh$date)
    sh$ticker <- as.character(sh$ticker)
    sh$permaticker <- as.numeric(sh$permaticker)
    sh$volume <- as.numeric(sh$volume)
    sh$closeunadj <- as.numeric(sh$closeunadj)
    ## Split-adjusted volume -> as-traded shares (open_sz is as-traded).
    ## A row without a usable close/closeunadj ratio has no ADV input.
    if (!is.null(sh$close)) {
        k <- as.numeric(sh$close) / sh$closeunadj
        k[!is.finite(k) | k <= 0] <- NA_real_
        sh$volume <- sh$volume * k
    }
    sh$dollar <- sh$closeunadj * sh$volume
    sh$gid <- ifelse(
        is.finite(sh$permaticker),
        paste0("P:", sh$permaticker),
        paste0("T:", sh$ticker)
    )
    o <- order(sh$gid, sh$date, sh$ticker)
    sh <- sh[o, , drop = FALSE]
    g <- sh$gid
    starts.ends <- open_cross_pred.by_group(g, function(starts, ends, n)
    {
        list(starts = starts, ends = ends)
    })
    adv.s <- rep(NA_real_, nrow(sh))
    adv.d <- rep(NA_real_, nrow(sh))
    for (k in seq_along(starts.ends$starts)) {
        i <- starts.ends$starts[[k]]
        j <- starts.ends$ends[[k]]
        idx <- i:j
        adv.s[idx] <- open_cross_pred.roll_mean_prior(
            sh$volume[idx], open_cross_pred.ADV.N, open_cross_pred.ADV.MIN
        )
        adv.d[idx] <- open_cross_pred.roll_mean_prior(
            sh$dollar[idx], open_cross_pred.ADV.N, open_cross_pred.ADV.MIN
        )
    }
    return(data.frame(
        date = sh$date,
        ticker = sh$ticker,
        permaticker = sh$permaticker,
        adv21_shares = adv.s,
        adv21_dollars = adv.d,
        stringsAsFactors = FALSE
    ))
}

open_cross_pred.compute <- function(
    ac, sh, target.from, target.to,
    tm = NULL)
{
    if (getOption("warn") > 0) {
        stopifnot(
            is.data.frame(ac),

            is.data.frame(sh)
        )
    }

    target.from <- as.Date(target.from)
    target.to <- as.Date(target.to)
    if (!nrow(ac)) {
        return(open_cross_pred.empty())
    }
    ac$date <- as.Date(ac$date)
    ac$ticker <- as.character(ac$ticker)
    ## Never treat the ticker "NA" as missing.
    ac$ticker[is.na(ac$ticker)] <- "NA"
    ac$open_sz <- as.numeric(ac$open_sz)
    ac$no_auction_open <- as.integer(ac$no_auction_open)
    ac$no_massive_trades <- as.integer(ac$no_massive_trades)
    ac$source <- as.character(ac$source)

    adv <- open_cross_pred.adv21(sh)
    join.map <- open_cross_pred.map_join_ticker(ac$ticker, adv$ticker)
    ac$join_ticker <- unname(join.map[ac$ticker])

    ## paste(NA) becomes "NA", which would match the ticker NA (Nano Labs).
    adv.key <- paste(as.character(adv$date), adv$ticker, sep = "\t")
    ac.key <- ifelse(
        is.na(ac$join_ticker) | !nzchar(ac$join_ticker),
        NA_character_,
        paste(as.character(ac$date), ac$join_ticker, sep = "\t")
    )
    m <- match(ac.key, adv.key)
    ac$permaticker <- adv$permaticker[m]
    ac$adv21_shares <- adv$adv21_shares[m]
    ac$adv21_dollars <- adv$adv21_dollars[m]

    ## Fallback: date-aware permaticker for names whose Massive ticker
    ## is not the Sharadar ticker on that date (delisted suffix, rename).
    need <- is.na(m)
    if (any(need) && !is.null(tm) && nrow(tm)) {
        ac$perm_fb <- open_cross_pred.map_permaticker(ac$ticker, ac$date, tm)
        adv.pkey <- paste(as.character(adv$date), adv$permaticker, sep = "\t")
        ac.pkey <- ifelse(
            is.na(ac$perm_fb) | !is.finite(ac$perm_fb),
            NA_character_,
            paste(as.character(ac$date), ac$perm_fb, sep = "\t")
        )
        m2 <- match(ac.pkey, adv.pkey)
        take <- need & !is.na(m2)
        if (any(take)) {
            ac$permaticker[take] <- adv$permaticker[m2[take]]
            ac$adv21_shares[take] <- adv$adv21_shares[m2[take]]
            ac$adv21_dollars[take] <- adv$adv21_dollars[m2[take]]
        }
        ac$perm_fb <- NULL
    }

    ok.y <- is.finite(ac$open_sz) & ac$open_sz > 0 &
        is.finite(ac$adv21_shares) & ac$adv21_shares > 0 &
        ac$no_auction_open != 1L & ac$no_massive_trades != 1L
    ac$y <- ifelse(ok.y, log(ac$open_sz / ac$adv21_shares), NA_real_)
    ac$no_open_excl <- ac$no_auction_open == 1L & ac$no_massive_trades != 1L

    ac$gid <- ifelse(
        is.finite(ac$permaticker),
        paste0("P:", ac$permaticker),
        paste0("T:", ac$ticker)
    )
    o <- order(ac$gid, ac$date, ac$ticker)
    ac <- ac[o, , drop = FALSE]

    n <- nrow(ac)
    p10 <- rep(NA_real_, n)
    p50 <- rep(NA_real_, n)
    p90 <- rep(NA_real_, n)
    n.obs <- integer(n)
    frac <- rep(NA_real_, n)
    starts.ends <- open_cross_pred.by_group(ac$gid, function(starts, ends, n)
    {
        list(starts = starts, ends = ends)
    })
    for (k in seq_along(starts.ends$starts)) {
        i <- starts.ends$starts[[k]]
        j <- starts.ends$ends[[k]]
        idx <- i:j
        yy <- ac$y[idx]
        p10[idx] <- open_cross_pred.roll_q_prior(
            yy, 0.10, open_cross_pred.TRAIL, open_cross_pred.MIN.Y
        )
        p50[idx] <- open_cross_pred.roll_q_prior(
            yy, 0.50, open_cross_pred.TRAIL, open_cross_pred.MIN.Y
        )
        p90[idx] <- open_cross_pred.roll_q_prior(
            yy, 0.90, open_cross_pred.TRAIL, open_cross_pred.MIN.Y
        )
        n.obs[idx] <- open_cross_pred.roll_count_prior(
            is.finite(yy), open_cross_pred.TRAIL
        )
        noo <- as.numeric(ac$no_open_excl[idx])
        ## Count sessions in the window; frac is mean of exclusive
        ## no-open, min 5 sessions in the prior 20.
        n.sess <- open_cross_pred.roll_count_prior(
            rep(TRUE, length(idx)), open_cross_pred.TRAIL
        )
        s.noo <- open_cross_pred.roll_count_prior(
            ac$no_open_excl[idx], open_cross_pred.TRAIL
        )
        fr <- ifelse(n.sess >= open_cross_pred.NOOPEN.MIN, s.noo / n.sess, NA_real_)
        frac[idx] <- fr
    }
    ac$n_obs <- n.obs
    ac$p10_ratio <- exp(p10)
    ac$p50_ratio <- exp(p50)
    ac$p90_ratio <- exp(p90)
    ac$frac_no_open <- frac

    keep <- ac$date >= target.from & ac$date <= target.to
    ac <- ac[keep, , drop = FALSE]
    return(open_cross_pred.as_rows(ac))
}

open_cross_pred.empty <- function()
{
    return(data.frame(
        date = as.Date(character()),
        ticker = character(),
        n_obs = integer(),
        adv21_shares = numeric(),
        adv21_dollars = numeric(),
        p10_ratio = numeric(),
        p50_ratio = numeric(),
        p90_ratio = numeric(),
        p10_shares = numeric(),
        p50_shares = numeric(),
        p90_shares = numeric(),
        p10_dollars = numeric(),
        p50_dollars = numeric(),
        p90_dollars = numeric(),
        frac_no_open = numeric(),
        method = character(),
        computed_at = as.POSIXct(character()),
        stringsAsFactors = FALSE
    ))
}

open_cross_pred.as_rows <- function(ac)
{
    if (getOption("warn") > 0) {
        stopifnot(is.data.frame(ac))
    }

    if (!nrow(ac)) return(open_cross_pred.empty())
    now <- as.POSIXct(Sys.time())
    return(data.frame(
        date = ac$date,
        ticker = ac$ticker,
        n_obs = as.integer(ac$n_obs),
        adv21_shares = ac$adv21_shares,
        adv21_dollars = ac$adv21_dollars,
        p10_ratio = ac$p10_ratio,
        p50_ratio = ac$p50_ratio,
        p90_ratio = ac$p90_ratio,
        p10_shares = ac$p10_ratio * ac$adv21_shares,
        p50_shares = ac$p50_ratio * ac$adv21_shares,
        p90_shares = ac$p90_ratio * ac$adv21_shares,
        p10_dollars = ac$p10_ratio * ac$adv21_dollars,
        p50_dollars = ac$p50_ratio * ac$adv21_dollars,
        p90_dollars = ac$p90_ratio * ac$adv21_dollars,
        frac_no_open = ac$frac_no_open,
        method = open_cross_pred.METHOD,
        computed_at = now,
        stringsAsFactors = FALSE
    ))
}

## Sharadar has no row for a date that has not traded yet. Add one per
## name that traded on the last Sharadar session: same ticker and
## permaticker, no volume or prices. adv21 then rolls the prior window
## exactly as it does for a historical date, and compute() groups the
## name by permaticker, so its history carries over to D.
open_cross_pred.sharadar_future <- function(sh, target.date)
{
    if (getOption("warn") > 0) {
        stopifnot(is.data.frame(sh))
    }

    target.date <- as.Date(target.date)
    if (!nrow(sh)) return(sh)
    d <- as.Date(sh$date)
    sh$volume <- as.numeric(sh$volume)
    last <- sh[d == max(d) & d < target.date, , drop = FALSE]
    if (!nrow(last)) return(sh)
    last$date <- format(target.date, "%Y-%m-%d")
    last$volume <- NA_real_
    last$close <- NA_real_
    last$closeunadj <- NA_real_
    return(rbind(sh, last))
}

## Predictions for a date that is not yet in auction_cross (the nightly
## default: tomorrow). Use each ticker's last session before D as the
## attachment point, then shift the "prior window" by computing on a
## synthetic row dated D.
open_cross_pred.compute_future <- function(
    ac, sh, target.date,
    tm = NULL)
{
    if (getOption("warn") > 0) {
        stopifnot(
            is.data.frame(ac),

            is.data.frame(sh)
        )
    }

    target.date <- as.Date(target.date)
    if (!nrow(ac)) return(open_cross_pred.empty())
    sh <- open_cross_pred.sharadar_future(sh, target.date)
    ac$date <- as.Date(ac$date)
    ac <- ac[ac$date < target.date, , drop = FALSE]
    if (!nrow(ac)) return(open_cross_pred.empty())
    ## One synthetic row per ticker, dated D, with no open yet.
    last <- !duplicated(ac$ticker, fromLast = TRUE)
    syn <- ac[last, , drop = FALSE]
    syn$date <- target.date
    syn$open_sz <- NA_real_
    syn$no_auction_open <- 0L
    syn$no_massive_trades <- 0L
    syn$source <- NA_character_
    ac <- rbind(ac, syn)
    return(open_cross_pred.compute(ac, sh, target.date, target.date, tm = tm))
}

open_cross_pred.upsert <- function(db, rows, database, table)
{
    if (getOption("warn") > 0) {
        stopifnot(
            is_database(db),

            is.data.frame(rows),

            is_string(database),

            is_string(table)
        )
    }

    if (!nrow(rows)) return(0L)
    fq <- open_cross_pred.fq(database, table)
    stage <- "open_cross_pred_stage"
    rows$date <- as.character(as.Date(rows$date))
    rows$ticker <- as.character(rows$ticker)
    rows$computed_at <- format(as.POSIXct(rows$computed_at), "%Y-%m-%d %H:%M:%S")
    DBI::dbExecute(db, sprintf("DROP TEMPORARY TABLE IF EXISTS `%s`", stage))
    DBI::dbExecute(db, sprintf("CREATE TEMPORARY TABLE `%s` LIKE %s", stage, fq))
    DBI::dbWriteTable(db, stage, rows, append = TRUE, row.names = FALSE)
    cols <- c(
        "n_obs", "adv21_shares", "adv21_dollars",
        "p10_ratio", "p50_ratio", "p90_ratio",
        "p10_shares", "p50_shares", "p90_shares",
        "p10_dollars", "p50_dollars", "p90_dollars",
        "frac_no_open", "method", "computed_at"
    )
    updates <- paste(sprintf("`%s` = VALUES(`%s`)", cols, cols), collapse = ", ")
    n <- DBI::dbExecute(
        db,
        paste(
            sprintf("INSERT INTO %s SELECT * FROM `%s`", fq, stage),
            "ON DUPLICATE KEY UPDATE", updates
        )
    )
    DBI::dbExecute(db, sprintf("DROP TEMPORARY TABLE IF EXISTS `%s`", stage))
    return(n)
}

open_cross_pred.fill <- function(
    db, from, to, database, table,
    rerun = FALSE)
{
    if (getOption("warn") > 0) {
        stopifnot(
            is_database(db),

            is_string(database),

            is_string(table),

            is_switch(rerun)
        )
    }

    from <- as.Date(from)
    to <- as.Date(to)
    days <- auction.trading_days(from, to, db)
    if (!length(days)) {
        logr_info("no trading days %s .. %s", from, to)
        return(invisible(0L))
    }
    if (!rerun && open_cross_pred.table_exists(db, database, table)) {
        have <- open_cross_pred.existing_dates(db, database, table, from, to)
        days <- setdiff(days, have)
        if (length(have)) {
            logr_info("skipping %s dates already in %s.%s", length(have), database, table)
        }
    }
    if (!length(days)) {
        logr_info("nothing to fill %s .. %s", from, to)
        return(invisible(0L))
    }
    tm <- open_cross_pred.pull_tickermap(db)
    ac.last <- try(
        DBI::dbGetQuery(db, "SELECT MAX(date) AS d FROM massive.auction_cross"),
        silent = TRUE
    )
    ac.max <- if (!inherits(ac.last, "try-error") && nrow(ac.last) &&
        !is.na(ac.last$d[1])) {
        as.Date(ac.last$d[1])
    } else {
        as.Date(NA)
    }

    total <- 0L
    for (d in days) {
        d <- as.Date(d)
        pull.from <- open_cross_pred.lookback_start(db, d, open_cross_pred.LOOKBACK)
        pull.to <- if (!is.na(ac.max) && d > ac.max) ac.max else (d - 1L)
        if (is.na(pull.to) || pull.to < as.Date(pull.from)) {
            logr_warn("%s: no auction history before this date", d)
            next
        }
        logr_debug("computing %s (%s .. %s)", d, pull.from, pull.to)
        t0 <- proc.time()[["elapsed"]]
        ac <- open_cross_pred.pull_auctions(db, pull.from, pull.to)
        if (is.na(ac.max) || d > ac.max) {
            sh <- open_cross_pred.pull_sharadar(db, pull.from, d - 1L)
            rows <- open_cross_pred.compute_future(ac, sh, d, tm = tm)
        } else {
            ## Include date D's auction rows as the universe; y on D is
            ## not used for D's own prediction (windows are strictly prior).
            ## Pull Sharadar through D too: ADV21 is joined on D's own row
            ## and rolls only the sessions before it.
            sh <- open_cross_pred.pull_sharadar(db, pull.from, d)
            ac.d <- open_cross_pred.pull_auctions(db, d, d)
            ac <- rbind(ac, ac.d)
            rows <- open_cross_pred.compute(ac, sh, d, d, tm = tm)
        }
        n <- open_cross_pred.upsert(db, rows, database, table)
        elapsed <- proc.time()[["elapsed"]] - t0
        logr_info("%s: upserted %s rows in %.1fs", d, comma_sep(nrow(rows)), elapsed)
        total <- total + nrow(rows)
    }
    return(invisible(total))
}

## Fill one chunk of target dates; returns the rows upserted.
open_cross_pred.fill_chunk <- function(db, chunk, tm, database, table)
{
    if (getOption("warn") > 0) {
        stopifnot(
            is_database(db),

            is_string(database),

            is_string(table)
        )
    }

    c.from <- as.Date(chunk[[1]])
    c.to <- as.Date(chunk[[length(chunk)]])
    pull.from <- open_cross_pred.lookback_start(db, c.from, open_cross_pred.LOOKBACK)
    logr_debug(
        "chunk %s .. %s (%s dates; pull from %s)",
        c.from, c.to, length(chunk), pull.from
    )
    t0 <- proc.time()[["elapsed"]]
    ac <- open_cross_pred.pull_auctions(db, pull.from, c.to)
    sh <- open_cross_pred.pull_sharadar(db, pull.from, c.to)
    t.pull <- proc.time()[["elapsed"]] - t0
    t1 <- proc.time()[["elapsed"]]
    rows <- open_cross_pred.compute(ac, sh, c.from, c.to, tm = tm)
    t.comp <- proc.time()[["elapsed"]] - t1
    t2 <- proc.time()[["elapsed"]]
    n <- open_cross_pred.upsert(db, rows, database, table)
    t.write <- proc.time()[["elapsed"]] - t2
    logr_info(
        "chunk %s..%s: %s rows (pull %.1fs, comp %.1fs, write %.1fs)",
        c.from, c.to, comma_sep(nrow(rows)), t.pull, t.comp, t.write
    )
    n.rows <- nrow(rows)
    rm(ac, sh, rows)
    gc(FALSE)
    return(n.rows)
}

## Faster path for a contiguous backfill: one pull per chunk of target
## dates, with a lookback prefix, then compute all target dates at once.
open_cross_pred.fill_range <- function(
    db, from, to, database, table,
    rerun      = FALSE,
    chunk.days = 180L)
{
    if (getOption("warn") > 0) {
        stopifnot(
            is_database(db),
            is_string(database),
            is_string(table),
            is_switch(rerun)
        )
    }
    from <- as.Date(from)
    to <- as.Date(to)
    days <- auction.trading_days(from, to, db)
    if (!length(days)) {
        logr_info("no trading days %s .. %s", from, to)
        return(invisible(0L))
    }
    if (!rerun && open_cross_pred.table_exists(db, database, table)) {
        have <- open_cross_pred.existing_dates(db, database, table, from, to)
        days <- setdiff(as.character(days), have)
        if (length(have)) {
            logr_info("skipping %s dates already in %s.%s", length(have), database, table)
        }
    } else {
        days <- as.character(days)
    }
    if (!length(days)) {
        logr_info("nothing to fill %s .. %s", from, to)
        return(invisible(0L))
    }
    tm <- open_cross_pred.pull_tickermap(db)
    ac.last <- try(
        DBI::dbGetQuery(db, "SELECT MAX(date) AS d FROM massive.auction_cross"),
        silent = TRUE
    )
    ac.max <- if (!inherits(ac.last, "try-error") && nrow(ac.last) &&
        !is.na(ac.last$d[1])) {
        as.Date(ac.last$d[1])
    } else {
        as.Date(NA)
    }
    future.days <- character()
    if (!is.na(ac.max)) {
        future.days <- days[as.Date(days) > ac.max]
        days <- days[as.Date(days) <= ac.max]
    }
    total <- 0L
    if (length(days)) {
        starts <- seq(1L, length(days), by = as.integer(chunk.days))
        for (s in starts) {
            e <- min(length(days), s + as.integer(chunk.days) - 1L)
            chunk <- days[s:e]
            total <- total + open_cross_pred.fill_chunk(db, chunk, tm, database, table)
        }
    }
    for (d in future.days) {
        total <- total + open_cross_pred.fill(db, d, d, database, table, rerun = TRUE)
    }
    return(invisible(total))
}
