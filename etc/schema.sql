-- massive.daily: one row per ticker per session from Massive grouped daily.
-- Raw prints (adjusted=false). A rerun replaces that day. Nothing else is deleted.
-- ticker is case-sensitive (utf8mb4_bin) so different case mixtures are distinct.

CREATE DATABASE IF NOT EXISTS massive;
USE massive;

CREATE TABLE IF NOT EXISTS `daily` (
  `date`         DATE         NOT NULL,
  `ticker`       VARCHAR(32)  NOT NULL COLLATE utf8mb4_bin,
  `open`         DOUBLE,
  `high`         DOUBLE,
  `low`          DOUBLE,
  `close`        DOUBLE,
  `volume`       DOUBLE,
  `vwap`         DOUBLE,
  `transactions` INT,
  `fetched_at`   DATETIME     NOT NULL,
  PRIMARY KEY (`date`, `ticker`)
) ENGINE=InnoDB DEFAULT CHARSET=utf8mb4 COLLATE=utf8mb4_unicode_ci;

CREATE TABLE IF NOT EXISTS `loaded` (
  `date`       DATE         NOT NULL,
  `status`     VARCHAR(32)  NOT NULL,
  `nrows`      INT,
  `error`      TEXT,
  `fetched_at` DATETIME     NOT NULL,
  PRIMARY KEY (`date`)
) ENGINE=InnoDB DEFAULT CHARSET=utf8mb4 COLLATE=utf8mb4_unicode_ci;

-- Current active US stocks universe from /v3/reference/tickers.
-- Full replace on each run of fill-tickers. Not a history.
CREATE TABLE IF NOT EXISTS `tickers` (
  `ticker`             VARCHAR(32)  NOT NULL COLLATE utf8mb4_bin,
  `name`               VARCHAR(255),
  `market`             VARCHAR(16),
  `locale`             VARCHAR(8),
  `primary_exchange`   VARCHAR(16),
  `type`               VARCHAR(16),
  `active`             BOOLEAN,
  `currency_name`      VARCHAR(16),
  `cik`                VARCHAR(16),
  `composite_figi`     VARCHAR(32),
  `share_class_figi`   VARCHAR(32),
  `last_updated_utc`   DATETIME,
  `fetched_at`         DATETIME     NOT NULL,
  PRIMARY KEY (`ticker`)
) ENGINE=InnoDB DEFAULT CHARSET=utf8mb4 COLLATE=utf8mb4_unicode_ci;

-- Splits from /stocks/v1/splits. Full replace on each run of fill-actions.
-- historical_adjustment_factor normalizes prices to today's share basis.
CREATE TABLE IF NOT EXISTS `splits` (
  `id`                           VARCHAR(128) NOT NULL,
  `ticker`                       VARCHAR(32)  NOT NULL COLLATE utf8mb4_bin,
  `execution_date`               DATE         NOT NULL,
  `split_from`                   DOUBLE,
  `split_to`                     DOUBLE,
  `adjustment_type`              VARCHAR(32),
  `historical_adjustment_factor` DOUBLE,
  `fetched_at`                   DATETIME     NOT NULL,
  PRIMARY KEY (`id`),
  KEY `idx_splits_ticker_date` (`ticker`, `execution_date`)
) ENGINE=InnoDB DEFAULT CHARSET=utf8mb4 COLLATE=utf8mb4_unicode_ci;
-- 
-- Dividends from /stocks/v1/dividends. Full replace on each run of fill-actions.
CREATE TABLE IF NOT EXISTS `dividends` (
  `id`                           VARCHAR(128) NOT NULL,
  `ticker`                       VARCHAR(32)  NOT NULL COLLATE utf8mb4_bin,
  `ex_dividend_date`             DATE,
  `declaration_date`             DATE,
  `record_date`                  DATE,
  `pay_date`                     DATE,
  `cash_amount`                  DOUBLE,
  `split_adjusted_cash_amount`   DOUBLE,
  `currency`                     VARCHAR(8),
  `distribution_type`            VARCHAR(32),
  `frequency`                    INT,
  `historical_adjustment_factor` DOUBLE,
  `fetched_at`                   DATETIME     NOT NULL,
  PRIMARY KEY (`id`),
  KEY `idx_dividends_ticker_date` (`ticker`, `ex_dividend_date`)
) ENGINE=InnoDB DEFAULT CHARSET=utf8mb4 COLLATE=utf8mb4_unicode_ci;

-- Upcoming holidays and early closes from /v1/marketstatus/upcoming.
-- Forward-looking only. Full replace on each run of fill-calendar.
CREATE TABLE IF NOT EXISTS `holidays` (
  `date`       DATE         NOT NULL,
  `exchange`   VARCHAR(16)  NOT NULL,
  `name`       VARCHAR(64),
  `status`     VARCHAR(16),
  `open`       DATETIME,
  `close`      DATETIME,
  `fetched_at` DATETIME     NOT NULL,
  PRIMARY KEY (`date`, `exchange`)
) ENGINE=InnoDB DEFAULT CHARSET=utf8mb4 COLLATE=utf8mb4_unicode_ci;

-- Tracking for the non-daily reference loads.
CREATE TABLE IF NOT EXISTS `ref_loaded` (
  `name`       VARCHAR(32)  NOT NULL,
  `status`     VARCHAR(32)  NOT NULL,
  `nrows`      INT,
  `error`      TEXT,
  `fetched_at` DATETIME     NOT NULL,
  PRIMARY KEY (`name`)
) ENGINE=InnoDB DEFAULT CHARSET=utf8mb4 COLLATE=utf8mb4_unicode_ci;
-- 
-- Standalone apply for an existing massive database:
--   mysql < etc/schema-auction.sql
-- Also included at the end of etc/schema.sql for fresh installs.


-- One row per ticker per session: the opening and closing auction prints.
-- Times are America/New_York wall-clock (no time zone stored).
-- source is rest, flatfile, or experiment. Upserts are idempotent and,
-- unless --overwrite, do not replace a row that came from a different source.
-- ticker is case-sensitive (utf8mb4_bin), same as massive.daily.

CREATE TABLE IF NOT EXISTS `auction_cross` (
  `date`              DATE         NOT NULL,
  `ticker`            VARCHAR(32)  NOT NULL COLLATE utf8mb4_bin,
  `listing_ex`        VARCHAR(16),
  `listing_ex_id`     INT,
  `open_px`           DOUBLE,
  `open_sz`           DOUBLE,
  `open_t`            DATETIME(6),
  `open_ex`           INT,
  `open_cond`         VARCHAR(64),
  `open_how`          VARCHAR(64),
  `close_px`          DOUBLE,
  `close_sz`          DOUBLE,
  `close_t`           DATETIME(6),
  `close_ex`          INT,
  `close_cond`        VARCHAR(64),
  `close_how`         VARCHAR(64),
  `no_auction_open`   BOOLEAN      NOT NULL DEFAULT 0,
  `no_auction_close`  BOOLEAN      NOT NULL DEFAULT 0,
  `no_massive_trades` BOOLEAN      NOT NULL DEFAULT 0,
  `source`            VARCHAR(16)  NOT NULL,
  `created_at`        DATETIME     NOT NULL,
  `updated_at`        DATETIME     NOT NULL,
  PRIMARY KEY (`date`, `ticker`),
  KEY `idx_auction_cross_ticker_date` (`ticker`, `date`),
  KEY `idx_auction_cross_source` (`source`, `date`)
) ENGINE=InnoDB DEFAULT CHARSET=utf8mb4 COLLATE=utf8mb4_unicode_ci;

-- Per-day load status, one row per date and source. A rerun replaces
-- the matching (date, source) row.

CREATE TABLE IF NOT EXISTS `auction_loaded` (
  `date`       DATE         NOT NULL,
  `source`     VARCHAR(16)  NOT NULL,
  `status`     VARCHAR(32)  NOT NULL,
  `nrows`      INT,
  `error`      TEXT,
  `fetched_at` DATETIME     NOT NULL,
  PRIMARY KEY (`date`, `source`)
) ENGINE=InnoDB DEFAULT CHARSET=utf8mb4 COLLATE=utf8mb4_unicode_ci;
-- 
-- Opening-cross size predictions for the next session. One row per
-- ticker per date, from data strictly before that date's open.
-- ADV comes from sharadar.stocks + extract_tickermap (see
-- etc/schema-open-cross-pred.sql). Standalone apply:
--   mysql < etc/schema-open-cross-pred.sql

CREATE TABLE IF NOT EXISTS `open_cross_pred` (
  `date`           DATE         NOT NULL,
  `ticker`         VARCHAR(32)  NOT NULL COLLATE utf8mb4_bin,
  `n_obs`          SMALLINT,
  `adv21_shares`   DOUBLE,
  `adv21_dollars`  DOUBLE,
  `p10_ratio`      DOUBLE,
  `p50_ratio`      DOUBLE,
  `p90_ratio`      DOUBLE,
  `p10_shares`     DOUBLE,
  `p50_shares`     DOUBLE,
  `p90_shares`     DOUBLE,
  `p10_dollars`    DOUBLE,
  `p50_dollars`    DOUBLE,
  `p90_dollars`    DOUBLE,
  `frac_no_open`   DOUBLE,
  `method`         VARCHAR(16)  NOT NULL,
  `computed_at`    DATETIME     NOT NULL,
  PRIMARY KEY (`date`, `ticker`),
  KEY `idx_open_cross_pred_ticker_date` (`ticker`, `date`),
  KEY `idx_open_cross_pred_method_date` (`method`, `date`)
) ENGINE=InnoDB DEFAULT CHARSET=utf8mb4 COLLATE=utf8mb4_unicode_ci;
