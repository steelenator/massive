### Massive grouped daily bars into MariaDB.
###
### API key is the contents of ~/.massive.
### Database connection comes from ~/.my.cnf.

massive.base.url     <- "https://api.massive.com"
massive.api.key.file <- path.expand("~/.massive")

massive.api.key <- function()
{
    ## First non-blank, non-comment line of ~/.massive.
    return(robr::read_key_file(massive.api.key.file))
}

massive.connect <- function()
{
    return(DBI::dbConnect(
        drv = RMariaDB::MariaDB(),
        default.file = path.expand("~/.my.cnf")
    ))
}

massive.fetch.daily <- function(
    date,
    api.key = massive.api.key())
{
    if (getOption("warn") > 0) {
        stopifnot(
            length(date) == 1,
            !is.na(date),

            is_string(api.key)
        )
    }

    req <- httr2::request(massive.base.url) |>
        httr2::req_url_path_append(
            "v2", "aggs", "grouped", "locale", "us", "market", "stocks",
            as.character(date)
        ) |>
        httr2::req_url_query(adjusted = "false", apiKey = api.key)
    resp <- massive.perform(req)

    status <- httr2::resp_status(resp)
    body <- try(httr2::resp_body_json(resp), silent = TRUE)

    ## HTTP-level failures.
    if (status == 403 || (is.list(body) && identical(body$status, "NOT_AUTHORIZED"))) {
        stop(sprintf(
            "%s: not entitled. Starter plan or better is required for same-day bars.",
            date
        ))
    }
    if (status != 200 || inherits(body, "try-error") || ! is.list(body)) {
        stop(sprintf("%s: HTTP %s", date, status))
    }

    ## A 200 can still carry a bad status or no results (holiday, too early).
    if (! isTRUE(body$status %in% c("OK", "DELAYED"))) {
        stop(sprintf(
            "%s: %s", date, massive.redact(body$status %||% body$error %||% "not OK")
        ))
    }
    if (is.null(body$resultsCount) || body$resultsCount == 0 ||
        length(body$results) == 0) {
        stop(sprintf(
            "%s: no results. Market closed, or the delayed bar is not out yet.",
            date
        ))
    }

    fetched.at <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")

    ## Build one column at a time.  A field missing from a bar (vw or n,
    ## say) becomes NA instead of breaking the data frame.
    results <- body$results

    field <- function(name)
    {
        return(vapply(
            X         = results,
            FUN       = function(r) as.numeric(r[[name]] %||% NA_real_),
            FUN.VALUE = numeric(1)
        ))
    }

    result <- data.frame(
        date         = as.character(date),
        ticker       = vapply(
            X         = results,
            FUN       = function(r) as.character(r$T),
            FUN.VALUE = character(1)
        ),
        open         = field("o"),
        high         = field("h"),
        low          = field("l"),
        close        = field("c"),
        volume       = field("v"),
        vwap         = field("vw"),
        transactions = field("n"),
        fetched_at   = fetched.at,
        stringsAsFactors = FALSE
    )
    return(result)
}

massive.replace.day <- function(db, date, df)
{
    if (getOption("warn") > 0) {
        stopifnot(
            is_database(db),

            length(date) == 1,
            !is.na(date),

            is.data.frame(df)
        )
    }

    DBI::dbWithTransaction(db, {
        DBI::dbExecute(
            db,
            "DELETE FROM daily WHERE date = ?",
            params = list(as.character(date))
        )
        DBI::dbWriteTable(
            db,
            name      = "daily",
            value     = df,
            append    = TRUE,
            row.names = FALSE
        )
        DBI::dbExecute(
            db,
            paste(
                "REPLACE INTO loaded (date, status, nrows, error, fetched_at)",
                "VALUES (?, 'ok', ?, NULL, ?)"
            ),
            params = list(as.character(date), nrow(df), df$fetched_at[1])
        )
    })

    result <- nrow(df)
    return(result)
}

## Called by fill-daily's error handler so loaded shows failed days too.
massive.record.error <- function(db, date, message)
{
    if (getOption("warn") > 0) {
        stopifnot(
            is_database(db),

            length(date) == 1,
            !is.na(date)
        )
    }

    if (! is.null(message) && ! is.na(message)) {
        message <- massive.redact(message)
    }
    DBI::dbExecute(
        db,
        paste(
            "REPLACE INTO loaded (date, status, nrows, error, fetched_at)",
            "VALUES (?, 'error', NULL, ?, ?)"
        ),
        params = list(
            as.character(date),
            message,
            format(Sys.time(), "%Y-%m-%d %H:%M:%S")
        )
    )
    return(invisible(NULL))
}

## Tracking for the reference jobs (tickers, splits, dividends, holidays).
massive.record.ref <- function(
    db, name, status,
    nrows = NA_integer_,
    error = NA_character_)
{
    if (getOption("warn") > 0) {
        stopifnot(
            is_database(db),

            is_string(name),

            is_string(status)
        )
    }

    if (is.null(nrows)) nrows <- NA_integer_
    if (is.null(error)) error <- NA_character_
    if (! is.na(error)) error <- massive.redact(error)
    DBI::dbExecute(
        db,
        paste(
            "REPLACE INTO ref_loaded (name, status, nrows, error, fetched_at)",
            "VALUES (?, ?, ?, ?, ?)"
        ),
        params = list(
            name,
            status,
            nrows,
            error,
            format(Sys.time(), "%Y-%m-%d %H:%M:%S")
        )
    )
    return(invisible(NULL))
}

## Strip the API key from text that may be logged, emailed, or stored.
massive.redact <- function(x)
{
    text <- paste(as.character(x), collapse = " ")
    key <- try(massive.api.key(), silent = TRUE)
    if (! inherits(key, "try-error") && is.character(key) && nzchar(key[1])) {
        text <- gsub(key[1], "<redacted>", text, fixed = TRUE)
    }
    text <- gsub("apiKey=[^&[:space:]\"']+", "apiKey=<redacted>", text)
    return(text)
}

## Perform a request, retrying timeouts, transport errors, HTTP 429, and 5xx
## (for example a transient 504) up to 3 tries with backoff.  Returns the last
## response; the caller checks its status.  Transport errors stop with a
## redacted message.
massive.perform <- function(req)
{
    if (getOption("warn") > 0) {
        stopifnot(inherits(req, "httr2_request"))
    }

    retry.max <- 3L
    backoff <- c(1, 3, 8)
    resp <- NULL
    for (attempt in seq_len(retry.max)) {
        resp <- try(
            req |>
                httr2::req_error(is_error = function(resp) FALSE) |>
                httr2::req_timeout(60) |>
                httr2::req_perform(),
            silent = TRUE
        )
        if (inherits(resp, "try-error")) {
            if (attempt == retry.max) {
                stop(sprintf(
                    "request failed after %s tries: %s", retry.max, massive.redact(resp)
                ))
            }
        } else {
            status <- httr2::resp_status(resp)
            if (! (status == 429L || status >= 500L) || attempt == retry.max) {
                return(resp)
            }
        }
        Sys.sleep(backoff[attempt])
    }
    return(resp)
}

## Follow next_url pagination. Returns a list of result objects.
massive.fetch.paginated <- function(
    path,
    query   = list(),
    api.key = massive.api.key())
{
    if (getOption("warn") > 0) {
        stopifnot(
            is_string(path),

            is.list(query),

            is_string(api.key)
        )
    }

    query$apiKey <- api.key
    parts <- strsplit(path, "/", fixed = TRUE)[[1]]
    parts <- parts[nzchar(parts)]
    req <- do.call(
        httr2::req_url_path_append,
        c(list(httr2::request(massive.base.url)), as.list(parts))
    )
    req <- httr2::req_url_query(req, !!!query)
    url <- httr2::req_get_url(req)

    all <- list()
    while (!is.null(url) && nzchar(url)) {
        resp <- massive.perform(httr2::request(url))

        status <- httr2::resp_status(resp)
        body <- try(httr2::resp_body_json(resp), silent = TRUE)

        if (status != 200 || inherits(body, "try-error") || !is.list(body)) {
            stop(sprintf("HTTP %s from %s", status, massive.redact(url)))
        }
        if (!is.null(body$status) && !identical(body$status, "OK")) {
            stop(sprintf(
                "%s: %s",
                massive.redact(url),
                massive.redact(body$status %||% body$error %||% "not OK")
            ))
        }

        if (!is.null(body$results) && length(body$results) > 0) {
            all <- c(all, body$results)
        }
        url <- body$next_url
        if (!is.null(url) && !grepl("apiKey=", url, fixed = TRUE)) {
            url <- paste0(url, ifelse(grepl("\\?", url), "&", "?"), "apiKey=", api.key)
        }
    }
    return(all)
}

massive.fetch.tickers <- function(api.key = massive.api.key())
{
    if (getOption("warn") > 0) {
        stopifnot(is_string(api.key))
    }

    results <- massive.fetch.paginated(
        "v3/reference/tickers",
        query = list(market = "stocks", active = "true", limit = 1000),
        api.key = api.key
    )

    fetched.at <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
    if (length(results) == 0) {
        stop("no tickers returned")
    }

    rows <- lapply(results, function(r) {
        data.frame(
            ticker           = r$ticker %||% NA_character_,
            name             = r$name %||% NA_character_,
            market           = r$market %||% NA_character_,
            locale           = r$locale %||% NA_character_,
            primary_exchange = r$primary_exchange %||% NA_character_,
            type             = r$type %||% NA_character_,
            active           = isTRUE(r$active),
            currency_name    = r$currency_name %||% NA_character_,
            cik              = r$cik %||% NA_character_,
            composite_figi   = r$composite_figi %||% NA_character_,
            share_class_figi = r$share_class_figi %||% NA_character_,
            last_updated_utc = r$last_updated_utc %||% NA_character_,
            fetched_at       = fetched.at,
            stringsAsFactors = FALSE
        )
    })
    df <- do.call(rbind, rows)
    df$last_updated_utc <- as.character(as.POSIXct(df$last_updated_utc, tz = "UTC"))
    return(df)
}

massive.replace.tickers <- function(db, df)
{
    if (getOption("warn") > 0) {
        stopifnot(
            is_database(db),

            is.data.frame(df)
        )
    }

    if (nrow(df) == 0) stop("no tickers to load")
    DBI::dbWithTransaction(db, {
        DBI::dbExecute(db, "DELETE FROM tickers")
        DBI::dbWriteTable(
            db, name = "tickers", value = df, append = TRUE, row.names = FALSE
        )
        massive.record.ref(db, "tickers", "ok", nrow(df))
    })
    return(nrow(df))
}

massive.fetch.splits <- function(api.key = massive.api.key())
{
    if (getOption("warn") > 0) {
        stopifnot(is_string(api.key))
    }

    results <- massive.fetch.paginated(
        "stocks/v1/splits",
        query = list(limit = 1000, sort = "execution_date.desc"),
        api.key = api.key
    )

    fetched.at <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
    if (length(results) == 0) stop("no splits returned")

    rows <- lapply(results, function(r) {
        data.frame(
            id                           = r$id %||% NA_character_,
            ticker                       = r$ticker %||% NA_character_,
            execution_date               = r$execution_date %||% NA_character_,
            split_from                   = r$split_from %||% NA_real_,
            split_to                     = r$split_to %||% NA_real_,
            adjustment_type              = r$adjustment_type %||% NA_character_,
            historical_adjustment_factor = r$historical_adjustment_factor %||% NA_real_,
            fetched_at                   = fetched.at,
            stringsAsFactors             = FALSE
        )
    })
    return(do.call(rbind, rows))
}

massive.fetch.dividends <- function(api.key = massive.api.key())
{
    if (getOption("warn") > 0) {
        stopifnot(is_string(api.key))
    }

    results <- massive.fetch.paginated(
        "stocks/v1/dividends",
        query = list(limit = 1000, sort = "ex_dividend_date.desc"),
        api.key = api.key
    )

    fetched.at <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
    if (length(results) == 0) stop("no dividends returned")

    rows <- lapply(results, function(r) {
        data.frame(
            id                           = r$id %||% NA_character_,
            ticker                       = r$ticker %||% NA_character_,
            ex_dividend_date             = r$ex_dividend_date %||% NA_character_,
            declaration_date             = r$declaration_date %||% NA_character_,
            record_date                  = r$record_date %||% NA_character_,
            pay_date                     = r$pay_date %||% NA_character_,
            cash_amount                  = r$cash_amount %||% NA_real_,
            split_adjusted_cash_amount   = r$split_adjusted_cash_amount %||% NA_real_,
            currency                     = r$currency %||% NA_character_,
            distribution_type            = r$distribution_type %||% NA_character_,
            frequency                    = r$frequency %||% NA_integer_,
            historical_adjustment_factor = r$historical_adjustment_factor %||% NA_real_,
            fetched_at                   = fetched.at,
            stringsAsFactors             = FALSE
        )
    })
    return(do.call(rbind, rows))
}

massive.replace.splits <- function(db, df)
{
    if (getOption("warn") > 0) {
        stopifnot(
            is_database(db),

            is.data.frame(df)
        )
    }

    if (nrow(df) == 0) stop("no splits to load")
    DBI::dbWithTransaction(db, {
        DBI::dbExecute(db, "DELETE FROM splits")
        DBI::dbWriteTable(
            db, name = "splits", value = df, append = TRUE, row.names = FALSE
        )
        massive.record.ref(db, "splits", "ok", nrow(df))
    })
    return(nrow(df))
}

massive.replace.dividends <- function(db, df)
{
    if (getOption("warn") > 0) {
        stopifnot(
            is_database(db),

            is.data.frame(df)
        )
    }

    if (nrow(df) == 0) stop("no dividends to load")
    DBI::dbWithTransaction(db, {
        DBI::dbExecute(db, "DELETE FROM dividends")
        DBI::dbWriteTable(
            db, name = "dividends", value = df, append = TRUE, row.names = FALSE
        )
        massive.record.ref(db, "dividends", "ok", nrow(df))
    })
    return(nrow(df))
}

massive.fetch.holidays <- function(api.key = massive.api.key())
{
    if (getOption("warn") > 0) {
        stopifnot(is_string(api.key))
    }

    req <- httr2::request(massive.base.url) |>
        httr2::req_url_path_append("v1", "marketstatus", "upcoming") |>
        httr2::req_url_query(apiKey = api.key)
    resp <- massive.perform(req)

    status <- httr2::resp_status(resp)
    body <- try(httr2::resp_body_json(resp), silent = TRUE)
    if (status != 200 || inherits(body, "try-error")) {
        stop(sprintf("holidays: HTTP %s", status))
    }
    ## This endpoint returns a bare array.
    if (!is.list(body) || length(body) == 0) {
        stop("holidays: empty response")
    }

    fetched.at <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
    rows <- lapply(body, function(r) {
        data.frame(
            date       = substr(r$date %||% NA_character_, 1, 10),
            exchange   = r$exchange %||% NA_character_,
            name       = r$name %||% NA_character_,
            status     = r$status %||% NA_character_,
            open       = r$open %||% NA_character_,
            close      = r$close %||% NA_character_,
            fetched_at = fetched.at,
            stringsAsFactors = FALSE
        )
    })
    df <- do.call(rbind, rows)
    df$open  <- as.character(as.POSIXct(df$open,  tz = "UTC"))
    df$close <- as.character(as.POSIXct(df$close, tz = "UTC"))
    return(df)
}

massive.replace.holidays <- function(db, df)
{
    if (getOption("warn") > 0) {
        stopifnot(
            is_database(db),

            is.data.frame(df)
        )
    }

    if (nrow(df) == 0) stop("no holidays to load")
    DBI::dbWithTransaction(db, {
        DBI::dbExecute(db, "DELETE FROM holidays")
        DBI::dbWriteTable(
            db, name = "holidays", value = df, append = TRUE, row.names = FALSE
        )
        massive.record.ref(db, "holidays", "ok", nrow(df))
    })
    return(nrow(df))
}

`%||%` <- function(a, b)
{
    if (is.null(a)) {
        result <- b
    } else {
        result <- a
    }
    return(result)
}
