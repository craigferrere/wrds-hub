# Run from research-tools. No login: WRDS answers are made up.
source("wrds-hub/R/startup.R")
wrds_load_tools()
fails <- function(expr, pattern) {
  m <- tryCatch({ force(expr); "" }, error = conditionMessage, warning = conditionMessage)
  if (!grepl(pattern, m)) stop("expected '", pattern, "', got '", m, "'")
}
con <- DBI::ANSI(); d <- as.Date; .crsp_schema <- function(...) "crsp_q_stock"
set.seed(1); days <- d("2016-01-01") + 0:99; mk <- rnorm(100, 0, .01)
.owner_query <- function(con, sql) if (grepl("factors_daily", as.character(sql))) data.frame(date = days, mktrf = mk, rf = 0.0001) else
  rbind(data.frame(permno = 5L, date = days, ret = 2 * mk + .0001), data.frame(permno = 6L, date = days, ret = -mk), data.frame(permno = 7L, date = days[1:20], ret = mk[1:20]))
r <- market_risk(c(5, 5, 7, 8), days[1], c(days[60], days[10], days[60], days[60]), c(6, 6, NA, 6), con = con)
stopifnot(abs(r$beta[1] - 2) < 1e-9, abs(r$cor_market[1] - 1) < 1e-9, r$idio_vol[1] < 1e-9, abs(r$cor_partner[1] + 1) < 1e-9, r$days[1] == 60, r$partner_days[1] == 60,
          is.na(r$beta[2]), r$days[2] == 10, is.na(r$beta[3]), r$days[4] == 0, is.na(r$cor_partner[4]))
fails(market_risk(5, "2016-02-01", "2016-01-01", con = con), "later end"); fails(market_risk(NA, "2016-01-01", "2016-02-01", con = con), "PERMNO")

last <- ""
.deal_query <- function(con, sql) { last <<- as.character(sql)
  data.frame(cusip6 = "000001", record_date = d(c("2016-05-01", "2016-08-01")), meeting_date = d("2016-06-01"), votes_for = 1) }
m <- suppressWarnings(get_meetings("00000110", "2016-01-01", "2016-12-31", about = c("merger", "acqui"), con = con))
stopifnot(nrow(m) == 2, is.na(m$record_date[2]), grepl("'000001'", last, fixed = TRUE), grepl("ILIKE '%acqui%'", last, fixed = TRUE), grepl("USING (companyid)", last, fixed = TRUE), inherits(m$meeting_date, "Date"))
fails(get_meetings("000001", "2016-01-01", "2016-12-31", con = con), "after the meeting"); stopifnot(!grepl("ILIKE", last))
fails(get_meetings("1", "2016-01-01", con = con), "CUSIP"); fails(get_meetings("000001", "2017-01-01", "2016-01-01", con = con), "before the end")
cat("risk and meetings: all checks passed\n")
