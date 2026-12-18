# Run from research-tools. No login: WRDS answers are replaced by fixed data.
source("wrds-hub/R/startup.R")
wrds_load_tools()
fails <- function(expr, pattern) {
  m <- tryCatch({ force(expr); "" }, error = conditionMessage, warning = conditionMessage)
  if (!grepl(pattern, m)) stop("expected '", pattern, "', got '", m, "'")
}
con <- DBI::ANSI()

# Index names and dates
stopifnot(identical(.wrds_index_check(c("S&P 500", "Russell 2000", "russell_midcap")), c("sp500", "russell2000", "russell_midcap")))
fails(.wrds_index_check("ftse"), "Unknown index")
fails(index_members("sp100", "2015-06-30", con = con), "leave out companies")
fails(index_members("sp500", c("2015-06-30", "2016-06-30"), con = con), "one date")
fails(index_members("sp500", "2015-13-30", con = con), "must look like")

# Membership lookup
.wrds_index_query <- function(con, sql) {
  if (grepl("min(mbrstartdt)", sql, fixed = TRUE)) return(data.frame(first = as.Date("1925-12-31"), last = as.Date("2026-09-30")))
  if (grepl("kind, id, d", sql, fixed = TRUE)) return(data.frame(idx = c(1L, 2L), permno = c(1L, 9L)))
  data.frame(as_of = as.Date("2024-12-31"), permno = c(1L, 2L, NA), permco = c(11L, 12L, NA),
             cusip8 = "x", ticker = "T", company_name = c("A", "B", "C"))
}
w <- NULL
m <- withCallingHandlers(index_members("sp500", "2024-12-31", con = con),
  warning = function(x) { w <<- conditionMessage(x); invokeRestart("muffleWarning") })
stopifnot(nrow(m) == 3L, grepl("1 of 3", w))
fails(index_members("sp500", "2026-12-01", con = con), "data run from")
r <- suppressWarnings(in_index(c("AAPL", "F", "ZZZ"), "2024-12-31", "sp500", con = con))
stopifnot(identical(r$sp500, c(TRUE, FALSE, NA)))
fails(in_index("004839", "2024-12-31", "sp500", con = con), "GVKEY or a six-digit CUSIP")

# Families: parent, hand check, rollup, same name, alone, and four owners under a government
q <- as.Date("2024-12-31")
.owner_query <- function(con, sql) {
  if (grepl("WITH o AS", sql, fixed = TRUE)) return(data.frame(
    owner_id = c("A", "1308KH-E", "C", "D", "E", "F", "G", "H", "I"),
    owner_name = c("Alpha", "Vanguard Capital", "Cee", "Dee Co. (13F Subfiler)", "Lone", "State Fund 1", "State Fund 2", "State Fund 2b", "State Fund 3"),
    parent = c("P", NA, NA, NA, NA, "GOV1", "GOV1", "GOV1", "GOV1"), rollup_parent = c(NA, NA, "R", NA, NA, "GOV1", NA, NA, NA),
    rollup_id = c("A", "1308KH-E", "R0", "D", NA, "F", "S2", "S2", NA)))
  if (grepl("AS gov", sql, fixed = TRUE)) return(data.frame(gov = "GOV1"))
  if (grepl("AS parent", sql, fixed = TRUE)) return(data.frame(name = "deeco", parent = "P"))
  data.frame(id = c("P", "002FYS-E", "R"), name = c("Parent", "Vanguard", "Roll"))
}
f <- .owner_families(con, q)
stopifnot(identical(f$family_id, c("P", "002FYS-E", "R", "P", "E", "F", "S2", "S2", "I")),
          identical(f$family_basis, c("FactSet parent", "checked by hand", "FactSet rollup", "same name", "on its own",
                                          rep("split from government", 4L))),
          f$family_name[5L] == "Lone", identical(f$family_name[6:9], c("State Fund 1", "State Fund 2", "State Fund 2", "State Fund 3")))

# Breadth counts a company once per family
assign(paste("held", q), data.frame(owner_id = c("A", "D", "A", "E"), permco = c(11L, 11L, 99L, 12L)), envir = .owner_cache)
.owner_query <- function(con, sql) data.frame(report_date = c(q, as.Date("2024-09-30")), n = c(100L, 100L))
b <- owner_breadth("2024-12-31", "sp500", con = con)
p <- b[b$family_id == "P", ]
stopifnot(p$companies == 2L, p$owners == 2L, p$sp500 == 1L, p$sp500_percent == 50)
.owner_query <- function(con, sql) data.frame(report_date = c(q, as.Date("2024-09-30")), n = c(10L, 100L))
fails(owner_breadth("2024-12-31", "sp500", con = con), "still arriving")
.owner_query <- function(con, sql) data.frame(report_date = as.Date(character()), n = integer())
fails(owner_breadth("2024-12-31", "sp500", con = con), "No 13F reports")

# Horizon: 1 trades little, 2 a lot, 3 skipped a quarter
step <- 0L
.owner_turnover_step <- function(con, q0, q1, managers) {
  step <<- step + 1L
  d <- data.frame(mgrno = 1:3, mgrname = c("Slow", "Fast", "Gap"), v0 = 100, v1 = 100,
                  buy = c(1, 50, 5), sell = c(9, 40, 5), n1 = 10)
  if (step == 2L) d <- d[1:2, ]
  d
}
h <- suppressWarnings(suppressMessages(owner_horizon("2024-12-31", c(1, 2, 3), con = con)))
h <- h[order(h$manager_number), ]
stopifnot(all.equal(h$turnover[1:2], c(1.01^4 - 1, 1.4^4 - 1)), identical(h$horizon, c("long", "short", NA)),
          identical(h$quarters_used, c(4L, 4L, 3L)))
fails(owner_horizon("2024-12-31", "abc", con = con), "manager numbers")

# SQL: filters stay inside the query
sql <- .owner_turnover_sql(con, as.Date("2024-09-30"), q, c(9385, 90457))
stopifnot(grepl("mgrno IN (9385, 90457)", sql, fixed = TRUE), grepl("avg_price", sql, fixed = TRUE))
cat("owner types ok\n")
