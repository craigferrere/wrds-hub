# Run from research-tools. No login: WRDS answers are made up.
source("wrds-hub/R/startup.R")
wrds_load_tools()
fails <- function(expr, pattern) {
  m <- tryCatch({ force(expr); "" }, error = conditionMessage, warning = conditionMessage)
  if (!grepl(pattern, m)) stop("expected '", pattern, "', got '", m, "'")
}
con <- DBI::ANSI(); d <- as.Date; .crsp_schema <- function(...) "crsp_q_stock"
close_to <- function(a, b) stopifnot(abs(a - b) < 1e-9)

# Stock matches: in use that day first, then another date, then the ticker.
stock <- function(permno, cusip, header, ticker, from, to, sub = "COM", issuer = "CORP", us = "Y") data.frame(permno = as.integer(permno), cusip, hdrcusip = header, ticker,
  namedt = d(from), nameenddt = d(to), sharetype = "NS", securitytype = "EQTY", securitysubtype = sub, issuertype = issuer, usincflg = us)
names_table <- rbind(stock(1, "00000110", "00000110", "AAA", "2000-01-01", "2010-01-01"), stock(2, "00000120", "00000120", "AAP", "2000-01-01", "2020-01-01", sub = "ETF"),
                     stock(3, "00000210", "00000299", "BBB", "2000-01-01", "2005-01-01"), stock(4, "99999910", "99999910", "CCC", "2000-01-01", "2020-01-01", issuer = "REIT"))
.owner_query <- function(con, sql) {
  sql <- as.character(sql)
  if (grepl("upper\\(ticker\\) IN", sql)) return(names_table[names_table$ticker %in% "CCC", ])
  names_table[names_table$permno != 4L, ]
}
m <- match_permno(c("000001", "000002", "000009", NA, "000009"), "2008-06-30", c(NA, NA, "CCC", NA, "ZZZ"), con = con)
stopifnot(identical(m$permno, c(1L, 3L, 4L, NA, NA)), m$stocks[1] == 2, m$matched_by[2] == "cusip (other date)", m$matched_by[3] == "ticker",
          identical(m$us_common, c(TRUE, TRUE, FALSE, NA, NA)), nrow(match_permno(character(), "2008-06-30", con = con)) == 0)
fails(match_permno("000001", NA, con = con), "date")
fails(match_permno(c("000001", "000002"), "2008-06-30", "A", con = con), "one ticker")

# Panel: shares are split-adjusted, two CUSIPs of one stock add up, a missing stock is reported.
cusip_history <- function(permno, con) data.frame(permno = c(5L, 5L, 6L, 7L), cusip8 = c("A", "B", "C", "A"), start = d(c("2000-01-01", "2016-01-01", "2000-01-01", "1980-01-01")),
                                                  end = d(c("2015-12-31", "2020-01-01", "2020-01-01", "1985-01-01")))
pulls <- list()
.owner_query <- function(con, sql) {
  sql <- as.character(sql)
  if (grepl("mthcumfacshr", sql)) return(data.frame(permno = c(5L, 5L, 5L, 6L), date = d(c("2015-12-31", "2016-02-29", "2016-03-31", "2016-03-31")),
    factor = c(2, 2, 1, 1), shares_out = c(1000, 1000, 1000, 500), market_value = 9))
  pulls[[length(pulls) + 1L]] <<- sql
  if (grepl("2015-12-31", sql)) data.frame(mgrno = c(1L, 1L), mgrname = "ONE", fdate = d(c("2015-12-31", "2015-12-31")), cusip8 = c("A", "B"), shares = c(100, 10))
  else data.frame(mgrno = 1L, mgrname = "ONE", fdate = d("2016-03-31"), cusip8 = "B", shares = 150)
}
p <- suppressMessages(owner_panel(c(5, 5, 6), c("2015-12-31", "2016-03-31", "2016-03-31"), con = con)); st <- attr(p, "stocks")
stopifnot(nrow(p) == 2, p$shares_adj[p$rdate == "2015-12-31"] == 220, p$shares_adj[p$rdate == "2016-03-31"] == 150, length(pulls) == 2,
          is.na(st$owned[st$permno == 6]), st$shares_out[st$permno == 6] == 500)
close_to(st$owned[st$permno == 5 & st$rdate == "2015-12-31"], .22)
stopifnot(identical(st$listed, c(TRUE, TRUE, TRUE)), st$thin[st$permno == 6], !st$thin[st$permno == 5])
more <- suppressMessages(owner_panel(c(5, 6), "2016-03-31", con = con, other_cusips = data.frame(permno = 6L, cusip8 = "B", start = d("2016-01-01"), end = d("2016-06-30"))))
stopifnot(nrow(more) == 1)
fails(owner_panel(5, "2015-12-30", con = con), "last day"); fails(owner_panel(NA, "2015-12-31", con = con), "PERMNO")

# The same changes come out of a saved panel.
x <- owner_changes(5, "2015-12-31", "2016-03-31", label = "deal", panel = p, con = con)
stopifnot(nrow(x) == 1, x$role == "stayer", x$trimmed == 70, x$manager_name == "ONE")
fails(owner_changes(5, "2015-12-31", "2016-03-31", panel = p["permno"], con = con), "Panel")

# Turnover: 1 of 2 top owners changes; then the same owners; then nobody.
h <- function(label, a, b) data.frame(label, manager_number = seq_along(a), shares_before = a, shares_after = b)
t <- top_owner_turnover(rbind(h("new", c(10, 10, 0), c(10, 0, 10)), h("same", c(5, 4, 1), c(10, 8, 1)), h("none", c(1, 1, 1), c(0, 0, 0))), k = 2)
close_to(t$jaccard[1], 2 / 3); close_to(t$cosine[1], .5); close_to(t$jaccard[2], 0); close_to(t$cosine[2], 0); stopifnot(is.na(t$jaccard[3]), t$n_after[3] == 0)
fails(top_owner_turnover(data.frame(label = 1)), "manager_number")

# An owner that only dropped out of the top list still counts in the cosine measure.
close_to(top_owner_turnover(h("slip", c(10, 9, 0), c(10, 1, 9)), k = 2)$cosine, 1 - 109 / (sqrt(181) * sqrt(182)))

.owner_query <- function(con, sql) data.frame(mgrno = c(1L, 2L), rdate = d(c("2016-03-31", "2015-12-31")))
stopifnot(identical(filed_13f(c(1, 2, 1), c("2016-03-31", "2016-03-31", "2015-12-31"), con), c(TRUE, FALSE, FALSE)))
fails(filed_13f(1, "2016-03-30", con), "last day")

close_to(gini(c(1, 1, 1, 1)), 0); close_to(gini(c(0, 0, 0, 1)), .75); stopifnot(is.na(gini(numeric())), is.na(gini(c(0, 0))))
cat("owner panel: all checks passed\n")
