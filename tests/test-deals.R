# Run from research-tools. No login: WRDS answers are made up.
source("wrds-hub/R/startup.R")
wrds_load_tools()
fails <- function(expr, pattern) {
  m <- tryCatch({ force(expr); "" }, error = conditionMessage, warning = conditionMessage)
  if (!grepl(pattern, m)) stop("expected '", pattern, "', got '", m, "'")
}
con <- DBI::ANSI(); d <- as.Date; last <- ""

# Deals: filters go in the query; Compustat fills in the state.
deals <- data.frame(deal_id = c(1, 2, 3), announced = d("2016-01-04"), closed = d(NA), withdrawn = d(NA), target = c("A CO", "B CO", "C CO"),
  buyer = "X", target_cusip6 = c("000001", "000002", NA), target_ticker = NA, target_nation = "US", target_status = "Public", form = "Merger",
  status = "Completed", tender = "No", stake_before = 30, stake_held = 100, percent_sought = 100, deal_value = 5)
firms <- data.frame(cusip6 = c("000001", "000001", "000001"), gvkey = c("10", "10", "11"), incorp = c("DE", "DE", "NV"))
.deal_query <- function(con, sql) {
  sql <- as.character(sql); if (grepl("comp.names", sql, fixed = TRUE)) return(firms)
  last <<- sql; deals
}
x <- get_deals("2014-01-01", "2016-12-31", stake = c(25, 100), sought = 100, form = c("Merger", "Acq. Rem. Int."), tender = FALSE, public = TRUE, con = con)
for (p in c("phda >= 25", "phda < 100", "psoughtown = 100", "'Acq. Rem. Int.'", "tender = 'No'", "tpublic = 'Public'")) stopifnot(grepl(p, last, fixed = TRUE))
stopifnot(identical(x$in_compustat, c(TRUE, FALSE, FALSE)), x$incorporated[1] == "DE;NV", x$gvkey[1] == "10;11",
          all(is.na(x$incorporated[2:3])), is.character(x$deal_id), inherits(x$closed, "Date"))
invisible(get_deals("2014-01-01", "2016-12-31", ids = "00000110", con = con))
stopifnot(grepl("'000001'", last, fixed = TRUE), !grepl("phda >=", last, fixed = TRUE), !grepl("tender =", last, fixed = TRUE))
fails(get_deals("2016-01-01", "2014-01-01", con = con), "before the end")
fails(get_deals("2014-01-01", "2016-01-01", stake = 25, con = con), "two numbers")
deals <- deals[0, ]
stopifnot(nrow(get_deals("2014-01-01", "2014-02-01", con = con)) == 0)

# Filings: CIKs always have ten digits.
.deal_query <- function(con, sql) { last <<- as.character(sql)
  data.frame(cik = "320193", company = "A", incorporated = "DE", form = "SC 13E3", filed = d("2015-01-02"), accession = "x") }
f <- find_filings("SC 13E3", "2015-01-01", "2015-12-31", state = "DE", con = con)
stopifnot(f$cik == "0000320193", grepl("IN ('DE')", last, fixed = TRUE))
invisible(find_filings("SC 13E3", "2015-01-01", "2015-12-31", con = con)); stopifnot(!grepl("regstate_inc IN", last))
cat("deals: all checks passed\n")
