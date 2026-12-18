# Market risk of stocks over dated windows.
#
#   market_risk(13134, "2016-01-01", "2016-04-30", partner = 14593)

# One row per window. Daily CRSP returns against the Fama-French market factor.
# beta and cor_market: with the market return above the risk-free rate.
# idio_vol: standard deviation of what the market line does not explain.
# cor_partner: with a second stock, such as the buyer in a merger.
market_risk <- function(permno, start, end, partner = NULL, min_days = 30L, con = wrds_start(reference = FALSE)) {
  permno <- as.integer(permno); n <- length(permno)
  start <- rep_len(as.Date(start), n); end <- rep_len(as.Date(end), n)
  partner <- if (is.null(partner)) rep(NA_integer_, n) else as.integer(rep_len(partner, n))
  if (!n || anyNA(permno) || anyNA(start) || anyNA(end) || any(start > end)) stop("Give a PERMNO, a start and a later end for each row.", call. = FALSE)
  market <- .owner_query(con, glue::glue_sql("SELECT date, mktrf, rf FROM ff.factors_daily WHERE date BETWEEN {min(start)} AND {max(end)}", .con = con))
  market$date <- as.Date(market$date)
  ret <- .risk_returns(data.frame(permno = c(permno, partner), start = c(start, start), end = c(end, end)), con)
  ret <- merge(ret, market, by = "date"); ret$excess <- ret$ret - ret$rf
  by_stock <- split(ret, ret$permno)
  pick <- function(p, i) { r <- by_stock[[as.character(p)]]; if (is.null(r)) return(NULL); r[r$date >= start[i] & r$date <= end[i], ] }
  out <- lapply(seq_len(n), function(i) {
    r <- pick(permno[i], i); days <- if (is.null(r)) 0L else nrow(r)
    v <- list(days = days, beta = NA_real_, cor_market = NA_real_, idio_vol = NA_real_, partner_days = 0L, cor_partner = NA_real_)
    if (days >= min_days && stats::sd(r$excess) > 0) {
      m <- stats::lm.fit(cbind(1, r$mktrf), r$excess)
      v$beta <- unname(m$coefficients[2L]); v$cor_market <- stats::cor(r$excess, r$mktrf); v$idio_vol <- stats::sd(m$residuals)
    }
    q <- if (is.na(partner[i]) || days == 0L) NULL else pick(partner[i], i)
    if (!is.null(q)) {
      both <- merge(r[c("date", "ret")], q[c("date", "ret")], by = "date"); v$partner_days <- nrow(both)
      if (nrow(both) >= min_days) v$cor_partner <- suppressWarnings(stats::cor(both$ret.x, both$ret.y))
    }
    v
  })
  tibble::as_tibble(cbind(data.frame(permno, start, end, partner), dplyr::bind_rows(out)))
}

.risk_returns <- function(k, con) {
  k <- k[!is.na(k$permno), ]
  # One range per stock covers all its windows; far-apart windows stay separate.
  k <- unique(k); out <- list()
  for (g in split(k, ceiling(seq_len(nrow(k)) / 400))) {
    values <- glue::glue_sql("({g$permno}::integer, {g$start}::date, {g$end}::date)", .con = con)
    out[[length(out) + 1L]] <- .owner_query(con, glue::glue_sql("
      WITH k(permno, a, b) AS (VALUES {DBI::SQL(paste(values, collapse = ', '))})
      SELECT DISTINCT s.permno::integer, s.dlycaldt AS date, s.dlyret AS ret FROM k JOIN {DBI::SQL(.crsp_schema())}.dsf_v2 s
        ON s.permno = k.permno AND s.dlycaldt BETWEEN k.a AND k.b
      WHERE s.dlyret IS NOT NULL AND abs(s.dlyret) <= 2", .con = con))
  }
  x <- unique(do.call(rbind, out)); x$date <- as.Date(x$date); x$ret <- as.numeric(x$ret)
  x
}
