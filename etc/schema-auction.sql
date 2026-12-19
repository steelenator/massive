-- Standalone apply for an existing massive database:
--   mysql < etc/schema-auction.sql
-- Also included at the end of etc/schema.sql for fresh installs.

CREATE DATABASE IF NOT EXISTS massive;
USE massive;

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
