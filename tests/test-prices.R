# Run from research-tools. No login: WRDS answers are replaced by fixed data.
source("wrds-hub/R/startup.R")
wrds_load_tools()
fails <- function(expr, pattern) {
  m <- tryCatch({ force(expr); "" }, error = conditionMessage, warning = conditionMessage)
  stopifnot(grepl(pattern, m))
}
# IDs
stopifnot(identical(.wrds_price_type(c("AAPL", "brk.b", "14593", "03783310", "037833100", "G29183", NA, "two words")),
                    c("ticker", "ticker", "permno", "cusip8", "cusip9", "cusip6", NA, NA)))
fails(.wrds_price_type("004839"), "GVKEY or a six-digit CUSIP")

# SQL
fake <- DBI::ANSI()
batch <- data.frame(idx = 1L, kind = "gvkey", id = "004839", s = as.Date("2024-01-01"), e = as.Date("2024-12-31"))
sql <- .wrds_prices_sql(fake, batch, "crsp_q_stock", "crsp_q_ccm", FALSE)
stopifnot(grepl("map(idx, permno, s, e)", sql, fixed = TRUE), grepl("crsp_q_stock.msf_v2", sql), !grepl("UNION", sql))
batch$id <- "x'; DROP"
stopifnot(grepl("x''; DROP", .wrds_prices_sql(fake, batch, "a", "b", TRUE), fixed = TRUE))

# Results
sent <- NULL
.wrds_prices_sql <- function(con, batch, stock, links, daily) { sent <<- batch; "rows" }
one <- .wrds_prices_empty()[1:2, ]
one$input_index <- 1L; one$permno <- 14593L; one$date <- as.Date(c("2020-08-31", "2020-07-31"))
one$price <- c(129.04, 425.04); one$shares_outstanding <- 1000; one$market_cap <- 5
one$price_factor <- c(1, 4); one$share_factor <- c(1, NA); one$us_common <- c(TRUE, FALSE)
.wrds_price_query <- function(con, sql) if (identical(sql, "rows")) one else data.frame(d = as.Date("2026-09-30"))
r <- get_prices("AAPL", "2020-07-01", "2020-08-31", con = NULL)
stopifnot(r$date[1L] == as.Date("2020-07-31"), all.equal(r$adj_price, c(106.26, 129.04)), is.na(r$adj_shares[1L]),
          all(r$shares_outstanding == 1e6), r$market_cap[1L] == 5000, grepl("2026-09-30", attr(r, "source")))
stopifnot(nrow(get_prices("AAPL", "2020-07-01", "2020-08-31", common_only = TRUE, con = NULL)) == 1L)
invisible(get_prices("4839", "2020-07-01", id_type = "gvkey", con = NULL)); stopifnot(sent$id == "004839")
invisible(get_prices("037833100", "2020-07-01", con = NULL)); stopifnot(sent$id == "03783310", sent$kind == "cusip8")
fails(get_prices("AAPL", "2026-01-01", "2026-12-01", con = NULL), "end on 2026-09-30")
fails(get_prices(c(14593, NA), "2020-01-01", con = NULL), "No prices for 1 of 2")
fails(get_prices("AAPL", "2020-13-01", con = NULL), "must be a date")
fails(get_prices("AAPL", "2021-01-01", "2020-01-01", con = NULL), "after the end")
fails(get_prices(c("A", "B"), rep("2020-01-01", 3), con = NULL), "one start date")
fails(get_prices(character(), "2020-01-01", con = NULL), "at least one")
fails(get_prices(data.frame(x = 1), "2020-01-01", con = NULL), "pick_company")
picked <- data.frame(asked_for = c("Ford", "zz"), company_name = c("FORD", NA), gvkey = c("004839", NA), permno = c("25785", NA))
fails(get_prices(picked, "2020-01-01", con = NULL), "No prices for 1 of 2: zz")

# 13F ownership steps
setClass("FakeCon", contains = "DBIConnection")
asked <- character()
setMethod("dbGetQuery", signature("FakeCon", "character"), function(conn, statement, ...) {
  asked <<- c(asked, as.character(statement))
  if (grepl("max\\(mthcaldt\\)", statement)) return(data.frame(last = as.Date("2026-09-30")))
  if (grepl("ncusip", statement)) return(data.frame(permno = 1, ncusip = "03783310", shrcd = 11, namedt = "2020-01-01", nameendt = "2026-09-30"))
  data.frame(permno = 1, date = as.Date("2026-06-30"), prc = -10, ret = .1, shrout = 2000, cfacpr = 2, cfacshr = 4)
})
con <- new("FakeCon")
last_sql <- function() asked[length(asked)]
m <- pull_crsp_monthly_stock(con, 1, "2026-01-01", "2026-06-30")
stopifnot(grepl("crsp_q_stock.msf_v2", last_sql()), m$prc == -10)
n <- pull_crsp_name_history(con, 1, "2026-01-01", "2026-06-30")
stopifnot(grepl("crsp_q_stock.stocknames_v2", last_sql()), grepl("shrcd IN (10, 11)", last_sql(), fixed = TRUE))
pull_crsp_name_history(con, 1, "2026-01-01", "2026-06-30", share_codes = NULL)
stopifnot(!grepl("shrcd IN", last_sql()))
q <- prepare_crsp_quarterly(build_crsp_monthly_security_panel(m, n))
stopifnot(q$P == 5, q$TSO == 8e6, q$ME == 20,
          prepare_crsp_quarterly(build_crsp_monthly_security_panel(m, n), crsp = "old")$ME == 40)
gone <- m; gone$prc <- gone$cfacpr <- gone$cfacshr <- NA_real_
g <- prepare_crsp_quarterly(build_crsp_monthly_security_panel(gone, n))
stopifnot(is.na(g$P), is.na(g$TSO), is.na(g$ME))
pull_crsp_monthly_stock(con, 1, "2020-01-01", "2024-12-31", crsp = "old")
stopifnot(grepl("FROM crsp.msf", last_sql(), fixed = TRUE))
options(wrds.crsp = "old"); pull_crsp_name_history(con, 1, "2020-01-01", "2024-12-31"); options(wrds.crsp = NULL)
stopifnot(grepl("crsp.msenames", last_sql(), fixed = TRUE))
fails(pull_crsp_monthly_stock(con, 1, "2026-01-01", "2026-12-31"), "end on 2026-09-30")
fails(pull_crsp_monthly_stock(con, 1, "2020-01-01", "2025-01-31", crsp = "old"), "end on 2024-12-31")
fails(pull_crsp_monthly_stock(con, 1, "2020-01-01", "2024-01-31", crsp = "latest"), "must be")
stopifnot(nrow(pull_crsp_monthly_stock(con, integer(), "2020-01-01", "2024-01-31")) == 0L)
cat("prices ok\n")
