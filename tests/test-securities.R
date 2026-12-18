# company_securities(): split terms, repeats, blanks and the check against Compustat. No connection needed.
suppressWarnings(suppressMessages({ library(dplyr); library(glue) }))
source("wrds-hub/R/securities.R")
fails <- function(code, text) { m <- tryCatch({ code; "" }, error = conditionMessage); stopifnot(grepl(text, m)) }
d <- as.Date
con <- DBI::ANSI()
class <- function(id, shares, name = "Common Stock", gvkey = "000001", basis = "period end") data.frame(gvkey = gvkey, issue_id = id,
  security_id = id, equity_class = name, equity_type = "Common Stock", issue_start = d(NA), issue_inactive = d(NA), period_end = d("2019-12-31"),
  filing_date = d("2020-02-01"), votes_per_share = 1, voting_status = "Actual voting Rights", shares_outstanding = shares, count_basis = basis)
comp <- function(total, factor = 1, gvkey = "000001") data.frame(gvkey = gvkey, period_end = d("2019-12-31"), total = total, factor = factor)
crsp <- function(permno, factor, so, price = 10, gvkey = "000001") data.frame(gvkey = gvkey, period_end = d("2019-12-31"), permno = permno,
  factor = factor, so = so, price = price)
ciq <- compustat <- stock <- NULL; down <- FALSE
.securities_query <- function(con, sql) {
  if (grepl("wrds_equity", sql, fixed = TRUE)) return(ciq)
  if (down) stop("no access")
  if (grepl("cshoq", sql, fixed = TRUE)) compustat else stock
}
run <- function(x, total = NULL, traded = NULL, keys = unique(x$gvkey)) {
  ciq <<- x; compustat <<- total; stock <<- traded; said <<- NULL
  withCallingHandlers(company_securities(keys, "2019-12-31", con = con),
    warning = function(w) { said <<- c(said, conditionMessage(w)); invokeRestart("muffleWarning") })
}
# No split: nothing changes, nothing is said.
r <- run(class("1", 1000), comp(1000), crsp(1L, 1, 1000))
stopifnot(r$shares_outstanding == 1000, r$split_factor == 1, r$total_check == "matches", is.null(said))
# A later 20:1 split is undone for every class, also one that does not trade.
r <- run(rbind(class("1", 6000), class("2", 1000, "Class B")), comp(350, 20), crsp(1L, 20, 300))
stopifnot(identical(r$shares_outstanding, c(300, 50)), identical(r$shares_listed, c(6000, 1000)), all(r$total_check == "matches"))
# Compustat's factor is wrong or missing, CRSP's fits; and the reverse.
stopifnot(run(class("1", 4000), comp(1000, 1), crsp(1L, 4, 1000))$shares_outstanding == 1000,
  run(class("1", 4000), comp(1000, NA), crsp(1L, 4, 1000))$shares_outstanding == 1000,
  run(class("1", 4000), comp(1000, 4), crsp(1L, 1, 1000))$shares_outstanding == 1000)
# Capital IQ did not restate this one, so it is left alone.
r <- run(class("1", 1000), comp(1000, 4), crsp(1L, 4, 1000))
stopifnot(r$shares_outstanding == 1000, r$split_factor == 1)
# A reverse split. No Compustat or CRSP. Nothing fits.
stopifnot(run(class("1", 10), comp(100, 0.1))$shares_outstanding == 100)
r <- run(class("1", 10)); stopifnot(r$shares_outstanding == 10, r$total_check == "not checked", is.null(said))
r <- run(class("1", 10), NULL, crsp(1L, 0.1, 100)); stopifnot(r$shares_outstanding == 100, r$total_check == "not checked")
r <- run(class("1", 5000), comp(1000, 2)); stopifnot(r$total_check == "differs", any(grepl("do not add up", said)))
r <- run(class("1", 0), comp(1e6, 1e-6)); stopifnot(is.na(r$shares_outstanding), r$total_check == "not checked")
r <- run(class("1", 0), comp(1000)); stopifnot(r$shares_outstanding == 0, r$total_check == "differs") # zero, no split
# Listed twice: keep the exact count. If they differ by over 1%, keep the one that fits and say so.
r <- run(rbind(class("1", 2469500000), class("1", 2469452884)), comp(2469453000))
stopifnot(nrow(r) == 1L, r$shares_outstanding == 2469452884, !r$repeats_differ, is.null(said))
r <- run(rbind(class("1", 1234567), class("1", 1500000)), comp(1500000))
stopifnot(nrow(r) == 1L, r$shares_outstanding == 1500000, r$repeats_differ, any(grepl("listed twice", said)))
r <- run(rbind(class("1", NA, basis = NA), class("1", 900)), comp(900)); stopifnot(nrow(r) == 1L, r$shares_outstanding == 900)
# Berkshire: only B split, A is worth 30 B, and Compustat counts in A shares.
b <- rbind(class("1", 1059001, "A"), class("2", 735349800, "B"))
r <- run(b, comp(1549000, 1), rbind(crsp(1L, 1, 1059001, 96600), crsp(2L, 50, 14706996, 3214)))
stopifnot(identical(r$shares_outstanding, c(1059001, 14706996)), identical(r$split_factor, c(1, 50)), all(r$total_check == "matches"))
# Blank counts stay blank. Several companies keep apart. Nothing found.
r <- run(class("1", NA, basis = NA), comp(1000)); stopifnot(is.na(r$shares_outstanding), r$total_check == "not checked")
r <- run(rbind(class("1", 4000), class("2", 700, gvkey = "000002")), rbind(comp(1000, 4), comp(700, 1, "000002")))
stopifnot(identical(r$shares_outstanding, c(1000, 700)), all(attr(r, "coverage")$status == "found equity observations"))
r <- run(class("1", 1)[0, ], keys = "000001"); stopifnot(nrow(r) == 0L, all(c("shares_listed", "total_check") %in% names(r)))
# Without Compustat and CRSP it still works and says so.
down <- TRUE; r <- run(class("1", 10)); stopifnot(r$shares_outstanding == 10, any(grepl("today's split terms", said)))
fails(company_securities("AAPL", "2019-12-31", con = con), "numeric GVKEYs")
cat("securities ok\n")
