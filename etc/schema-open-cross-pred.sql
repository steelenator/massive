-- Standalone apply for an existing massive database:
--   mysql < etc/schema-open-cross-pred.sql
-- Also included at the end of etc/schema.sql for fresh installs.

CREATE DATABASE IF NOT EXISTS massive;
USE massive;

-- One row per ticker per session: the predicted opening-cross size for
-- that date's open, made only from data strictly before that open.
--
-- adv21_shares is the mean as-traded volume (split-adjusted
-- sharadar.stocks.volume * close / closeunadj) from sharadar.stocks
-- over the prior 21 Sharadar sessions (min 10), grouped by permaticker
-- via extract_tickermap, as of the prior session. Auction tickers are
-- joined by exact ticker, then '.' -> '-', then a date-aware
-- permaticker lookup (renames and delisted suffixes such as ANSS vs
-- ANSS1). Not from extract_daily, which stores the current ticker on
-- historical rows and is a narrower extract. adv21_dollars is the mean
-- of closeunadj * volume over the same window, not
-- extract_daily.dollarvolume (that column uses split-adjusted close,
-- so it is wrong around splits). ETF/fund products have no Sharadar
-- price table on this host, so those rows keep NULL ADV and quantiles.
--
-- p10/p50/p90_ratio are exp() of the empirical (type 7) quantiles of
-- log(open_sz / adv21_shares) over the prior 20 auction sessions with
-- at least 8 observations. Log-space matches the 10-year experiment's
-- trailing-20 baseline (p10 coverage ~15%). p*_shares = p*_ratio *
-- adv21_shares; p*_dollars = p*_ratio * adv21_dollars.
--
-- frac_no_open is the share of those prior 20 sessions with an
-- exclusive missing open (no_auction_open and not no_massive_trades),
-- requiring at least 5 sessions. method is trail20. ticker is
-- case-sensitive (utf8mb4_bin), same as auction_cross.
-- n_obs is the count of finite log-ratios in the prior 20 sessions.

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
