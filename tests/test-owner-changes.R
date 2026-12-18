# Run from research-tools. No login: WRDS answers are made up.
source("wrds-hub/R/startup.R")
wrds_load_tools()
fails <- function(expr, pattern) {
  m <- tryCatch({ force(expr); "" }, error = conditionMessage, warning = conditionMessage)
  if (!grepl(pattern, m)) stop("expected '", pattern, "', got '", m, "'")
}
con <- DBI::ANSI(); d <- as.Date

# A 2-for-1 split falls between the quarters, so 100 old shares equal 200 new ones.
quarters <- list("2015-12-31" = data.frame(manager_number = 1:3, manager_name = c("LEAVES", "STAYS", "ADDS"), shares = c(100, 100, 50), file_date = d("2015-12-31")),
                 "2016-03-31" = data.frame(manager_number = 2:4, manager_name = c("STAYS NEW", "ADDS", "ARRIVES"), shares = c(200, 160, 30), file_date = d("2016-03-31")))
get_owners <- function(date, permno, label, con, ...) do.call(rbind, lapply(seq_along(permno), function(i) {
  if (permno[i] == 99) return(NULL)
  cbind(input_index = i, quarters[[as.character(date[i])]]) }))
.owner_query <- function(con, sql) {
  sql <- as.character(sql)
  if (grepl("dlycumfacshr", sql)) {
    k <- regmatches(sql, gregexpr("\\((\\d+)::integer, (\\d+)::integer, '([0-9-]+)'::date\\)", sql))[[1]]
    return(data.frame(i = as.integer(sub("\\((\\d+).*", "\\1", k)), f = ifelse(grepl("2015", k), 2, 1)))
  }
  if (grepl("stocknames", sql)) return(data.frame(permno = 5L, cusip8 = c("00000110", "00000120"), start = d("2010-01-01"), end = d("2012-01-01")))
  data.frame(group = "BIG", positions = 12L, managers = 2L)
}
x <- owner_changes(5, "2015-12-31", "2016-03-31", label = "deal", con = con)
row <- function(m) x[x$manager_number == m, ]
stopifnot(nrow(x) == 4, row(1)$role == "exiter", row(1)$exit == 200, row(2)$role == "stayer", row(2)$added == 0, row(2)$trimmed == 0,
          row(3)$added == 60, row(4)$role == "entrant", row(4)$entry == 30, row(4)$shares_before == 0,
          row(2)$name_before == "STAYS", row(2)$manager_name == "STAYS NEW", is.na(row(4)$name_before), all(x$label == "deal"))
stopifnot(abs(sum(x$shares_after - x$shares_before) - sum(x$entry - x$exit + x$added - x$trimmed)) < 1e-9)
fails(owner_changes(c(5, 99), "2015-12-31", "2016-03-31", label = c("a", "b"), con = con), "No owners found for: b")
fails(owner_changes(5, "2015-12-30", "2016-03-31", con = con), "last day of a quarter")
fails(owner_changes(5, "2016-03-31", "2015-12-31", con = con), "before the second")
fails(owner_changes(c(5, 6), "2015-12-31", "2016-03-31", label = c("a", "a"), con = con), "different")
fails(owner_changes(NA, "2015-12-31", "2016-03-31", con = con), "PERMNO")

stopifnot(identical(split_factor(c(5, 5), c("2015-12-31", "2016-03-31"), con), c(2, 1)), length(split_factor(integer(), character(), con)) == 0)
h <- cusip_history(c(5, 5, NA), con); stopifnot(nrow(h) == 2, h$cusip8[1] == "00000110", nrow(cusip_history(integer(), con)) == 0)
s <- portfolio_size(data.frame(mgrno = 1:2, rdate = d("2015-12-31"), group = "BIG"), con)
stopifnot(s$positions == 12, s$rdate == d("2015-12-31"))
fails(portfolio_size(data.frame(mgrno = 1), con), "rdate")
fails(portfolio_size(data.frame(mgrno = NA, rdate = d("2015-12-31")), con), "Every row")
cat("owner changes: all checks passed\n")
