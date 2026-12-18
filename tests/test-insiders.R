# Run from research-tools. No login: WRDS answers are replaced by fixed data.
source("wrds-hub/R/startup.R")
wrds_load_tools()
fails <- function(expr, pattern) {
  m <- tryCatch({ force(expr); "" }, error = conditionMessage, warning = conditionMessage)
  if (!grepl(pattern, m)) stop("expected '", pattern, "', got '", m, "'")
}
proxy <- data.frame(input_index = 1L, executive = "Ann Founder", last = "Founder", first = "Ann", proxy_year = 2018L,
  proxy_filed = as.Date("2019-04-15"), proxy_reported = 90000)
con <- DBI::ANSI()
d <- as.Date

# Inputs
a <- .insider_inputs(c("SGEN", "14593"), "2020-12-31", 5, NULL, "auto")
stopifnot(all(a$start == d("2015-12-31")), identical(a$id_type, c("ticker", "permno")))
stopifnot(.insider_inputs("SGEN", "2020-12-31", "all", NULL, "auto")$start == d("1980-01-01"),
          .insider_inputs("SGEN", "2020-02-29", 1, NULL, "auto")$start == d("2019-02-28"),
          .insider_inputs("SGEN", "2020-12-31", 5, "2020-06-01", "auto")$start == d("2020-06-01"))
fails(.insider_inputs("SGEN", "2020-12-31", -1, NULL, "auto"), "number of years")
fails(.insider_inputs("SGEN", "2020-12-31", 5, "2021-01-01", "auto"), "must not be after")
fails(.insider_inputs("037833", "2020-12-31", 5, NULL, "auto"), "GVKEY or a six-digit CUSIP")
stopifnot(identical(.insider_class(c("COM", "COM B", "ORD", "RSTK")), c("", "B", "", NA)))

# Company 1: a fund and its manager file together; the manager's old form repeats the fund's block.
# A director holds the fund's exact number indirectly. A holder's shares predate a 2-for-1 split.
line <- function(id, owner, kind, security, held, n, when, filed = when, filing, underlying = NA, price = NA, code = "S") data.frame(
  input_index = 1L, permco = 7L, company = "TEST CO", form = "4", filed = d(filed), trade_date = d(when), insider = owner, insider_id = id,
  role_code = "D", kind = kind, security = security, underlying = underlying, code = code, ad = "D", shares = 1, price = price,
  shares_held = n, held = held, amend = NA, units = NA_real_, quality_code = "R", filing_id = filing, line = 1L)
raw <- rbind(
  line("1", "BIG FUND L P", "stock", "COM", "D", 500, "2019-01-10", filing = "a"),
  line("2", "SMITH JOHN A", "stock", "COM", "I", 450, "2017-01-10", filing = "b"),
  line("2", "SMITH JOHN A", "stock", "COM", "D", 20, "2017-01-10", filing = "c"),
  line("3", "JONES MARY", "stock", "COM", "I", 20000, "2018-06-01", filing = "e"),
  line("4", "PARENT INC", "stock", "COM", "D", 10000, "2017-06-01", filing = "f"),
  line("5", "OLD MAN", "stock", "COM", "D", 90, "2019-03-01", "2019-03-02", filing = "g"),
  line("5", "OLD MAN", "stock", "COM", "D", 70, "2018-01-01", "2019-06-01", filing = "h"), # late amended form
  line("6", "FOUNDER ANN", "derivative", "UKN", "D", 800, "2019-03-01", filing = "i", underlying = "COM", price = 0),
  line("7", "TYPO PAT", "stock", "COM", "D", 999999999999, "2019-03-01", filing = "j"),
  line("8", "GONE BOB", "stock", "COM", "D", 0, "2019-03-01", filing = "k"),
  line("9", "CLASSB LEE", "stock", "COM B", "D", 60, "2019-03-01", filing = "m"),
  line("10", "MOVED SAM", "stock", "COM", "I", 15000, "2018-12-31", filing = "n"),
  line("10", "MOVED SAM", "stock", "COM", "D", 15000, "2019-03-01", filing = "o"),
  line("10", "MOVED SAM", "stock", NA, NA, 9000, "2019-04-01", filing = "q"),
  line("9", "CLASSB LEE", "blank", NA, NA, NA, "2019-03-01", filing = "p"))
raw$shares_held[raw$filing_id == "f"] <- 10000 # 20,000 after the split
sec <- function(acc, when, cik, owner, entity = FALSE) data.frame(cik = "0000000001", accession = acc, form = "4", filed = d(when),
  owner_cik = cik, owner = owner, entity = entity)
filings <- rbind(
  sec("A1", "2019-01-10", "c1", "Big Fund, L.P.", TRUE), sec("A1", "2019-01-10", "c2", "Smith John A"),
  sec("A2", "2017-01-10", "c2", "SMITH JOHN A"), sec("A3", "2019-03-02", "c5", "Old Man"), sec("A4", "2017-06-01", "c4", "Parent Inc", TRUE))
fundq <- NULL
.insider_query <- function(con, sql) {
  has <- function(x) grepl(x, sql, fixed = TRUE)
  if (has("anncomp")) return(proxy)
  if (has("WITH input(idx")) return(data.frame(input_index = 1L, permco = 7L, company = "TEST CO", cusip6 = c("111111", "222222")))
  if (has("wciklink_cusip")) return(data.frame(cusip6 = "111111", cik = "0000000001"))
  if (has("comp.company") && !has("cshoq")) return(data.frame(permco = 7L, cik = "0000000001"))
  if (has("tr_insiders.table1")) return(raw)
  if (has("wrds_forms_reg")) return(filings)
  if (has("cshoq")) return(fundq)
  if (has("lag(m.dlycumfacshr)")) return(data.frame(permco = 7L, permno = 70L, d = d(c("2015-01-02", "2018-01-02")), f = c(2, 1)))
  if (has("AS so")) return(data.frame(permco = 7L, permno = 70L, d = d("2019-12-31"), so = 1e6, f = 1, class = "", price = 10))
  stop("unexpected query: ", substr(sql, 1, 80))
}
g <- get_insiders("TEST", "2019-12-31", con = con)
stopifnot(nrow(g) == nrow(raw), g$filers[g$filing_id == "a"] == 2L, g$filed_with[g$filing_id == "a"] == "Smith John A",
          g$accession[g$filing_id == "b"] == "A2", is.na(g$accession[g$filing_id == "j"]), g$transaction[1L] == "sold",
          sum(g$kind == "blank") == 1L, attr(g, "coverage")$status == "found")

h <- insider_holdings("TEST", "2019-12-31", con = con)
row <- function(id, how) h[h$insider_id == id & h$held == how, ]
stopifnot(
  row("1", "direct")$counted, !row("2", "indirect")$counted, grepl("same block as BIG FUND", row("2", "indirect")$why_not),
  row("2", "direct")$counted, row("2", "direct")$shares == 40,                       # a person's own shares; split
  row("4", "direct")$shares == 20000, row("4", "direct")$counted, !row("3", "indirect")$counted, # same number after the split
  row("5", "direct")$shares == 90,                                                   # not the late amended form
  !row("6", "direct")$counted, grepl("not part of", row("6", "direct")$why_not), # no untraded class known
  grepl("more than all shares", row("7", "direct")$why_not), !any(h$insider_id == "8"),
  is.na(row("9", "direct")$percent_of_class), grepl("not traded", row("9", "direct")$outstanding_note), !row("9", "direct")$counted,
  row("10", "not stated")$counted == FALSE, row("10", "direct")$counted, !row("10", "indirect")$counted)
t <- attr(h, "class_totals")
stopifnot(t$shares[t$security == "COM"] == 500 + 40 + 20000 + 90 + 15000, abs(t$percent[t$security == "COM"] - 3.563) < 1e-9,
          abs(t$percent_over_2_years_old[t$security == "COM"] - 2.004) < 1e-9)

# An untraded class: 300,000 shares in Compustat that CRSP lacks. Class B counts in the company total.
fundq <- data.frame(permco = 7L, day = d("2019-12-31"), datadate = d("2019-09-30"), total = 1.3e6, permno = 70L, so_then = 1e6, f_then = 1)
raw0 <- raw
conv <- function(n, units, when, filing, ...) { z <- line("6", "FOUNDER ANN", "derivative", "UKN", "I", n, when, filing = filing, underlying = "COM", price = 0, code = "C"); z$units <- units; z$shares <- units; z }
raw <- rbind(raw0[raw0$filing_id != "i", ],
  conv(40000, 1000, "2017-06-01", "r1"), conv(79000, 1000, "2018-06-01", "r2"),   # two trusts; the first is 80,000 after the split
  conv(78000, 1000, "2019-02-01", "r3"), conv(5000, 100, "2019-03-01", "r4"),
  line("11", "VOTES ONLY LP", "stock", "COM D", "D", 5e6, "2019-03-01", filing = "s"),
  line("12", "OTHER LEE", "stock", "COM D", "D", 100, "2019-03-01", filing = "u"),
  line("13", "PRIOR LEE", "stock", "COM B", "I", 290000, "2018-03-01", filing = "v"))
w <- NULL
h3 <- withCallingHandlers(insider_holdings("TEST", "2019-12-31", con = con),
  warning = function(x) { w <<- c(w, conditionMessage(x)); invokeRestart("muffleWarning") })
f <- h3[h3$insider_id == "6", ]
stopifnot(identical(sort(f$shares), c(5000, 78000)), all(f$counted), all(h3$company_shares == 1.3e6),
  abs(sum(f$percent) - 100 * 83000 / 1.3e6) < 1e-9, all(is.na(f$percent_of_class)),
  h3$counted[h3$insider_id == "9" & h3$kind == "stock"],
  grepl("more than the untraded shares left", h3$why_not[h3$insider_id == "13"]),
  grepl("votes only", h3$why_not[h3$insider_id == "12"]), !any(h3$counted[h3$insider_id %in% c("11", "12", "13")]),
  attr(h3, "totals")$outstanding == 1.3e6)
p <- attr(h3, "proxy_check")
stopifnot(nrow(p) == 1L, p$form_shares == 83000, p$proxy_shares == 90000, !p$forms_look_low) # 8% low
n <- suppressMessages(fill_insider_gaps(h3))
stopifnot(nrow(n) == nrow(h3), nrow(attr(n, "gaps")) == 0L)
fails(fill_insider_gaps(h3[, 1:5]), "before filtering"); fails(fill_insider_gaps(as.data.frame(h3)[0, 1:3]), "before filtering")
# A gap of 117,000 shares is filled and counts once.
holdings <- function(shares, first = "Ann", last = "Founder") {
  proxy <<- data.frame(input_index = 1L, executive = paste(first, last), last = last, first = first, proxy_year = 2018L,
    proxy_filed = d("2019-04-15"), proxy_reported = shares)
  suppressWarnings(suppressMessages(insider_holdings("TEST", "2019-12-31", con = con)))
}
fill <- function(h) suppressMessages(fill_insider_gaps(h))
h4 <- holdings(2e5); a <- fill(h4); g <- attr(a, "gaps"); r <- a[a$kind == "proxy", ]
stopifnot(g$filled, nrow(r) == 1L, r$shares == 117000, abs(r$percent - 9) < 1e-9, r$insider == "FOUNDER ANN", r$counted,
  r$held_on == d("2019-03-16"), r$filed == d("2019-04-15"), r$insider_id == "6",
  abs(attr(a, "totals")$percent - attr(h4, "totals")$percent - 9) < 1e-9, nrow(a) == nrow(h4) + 1L,
  grepl("ExecuComp", attr(a, "source")), !any(h4$kind == "proxy"))
fails(fill_insider_gaps(a), "already filled")
# Not filled: no room, or the same shares may be counted under a relative.
why <- function(h) attr(fill(h), "gaps")$why_not
stopifnot(grepl("untraded shares left", why(holdings(7e5))), grepl("100%", why(holdings(2e6))))
k <- h4; k$insider[which(k$insider_id == "1" & k$counted)[1L]] <- "FOUNDER TRUST"
stopifnot(is.na(why(k)))                                                             # a small relative, and Ann files forms
k$economic_shares[k$insider == "FOUNDER TRUST"] <- 70000
stopifnot(grepl("share with, FOUNDER TRUST", why(k)))
k$economic_shares[k$insider == "FOUNDER TRUST"] <- 116000
stopifnot(grepl("about the same as FOUNDER TRUST", why(k)))
# Someone who files no forms is filled too, under the proxy's name.
b <- fill(holdings(5e4, "Zed", "Absent"))
stopifnot(attr(b, "gaps")$filled, b$insider[b$kind == "proxy"] == "ZED ABSENT", b$shares[b$kind == "proxy"] == 5e4)
# Compustat already on post-split terms: 2 million is a 2:1 split of CRSP's 1 million, not an untraded class.
now <- data.frame(permco = 7L, permno = 70L, so = 2e6, f = 1, class = "", price = 10, as_of = d("2019-12-31"))
fundq <- data.frame(permco = 7L, day = d("2019-12-31"), datadate = d("2019-09-30"), total = 2e6, permno = 70L, so_then = 1e6, f_then = 2)
y <- data.frame(permco = 7L, as_of = d("2019-12-31"), kind = "stock", class = "", shares = 10, conversion_rate = 1)
stopifnot(.insider_company_shares(con, y, now)$untraded == 0)
# The same with a 20:1 split and an untraded class of 7% of the traded shares.
now$so <- 2e7; fundq$total <- 2.14e7; fundq$f_then <- 20
stopifnot(abs(.insider_company_shares(con, y, now)$untraded - 1.4e6) < 1)
# The usual case: Compustat still on the old terms.
fundq$total <- 1.07e6
stopifnot(abs(.insider_company_shares(con, y, now)$untraded - 1.4e6) < 1)
# Berkshire: A is worth 1,500 B. Buffett's A is counted as B.
now <- data.frame(permco = 7L, permno = c(1L, 2L), so = c(5e5, 1e9), f = 1, class = c("A", "B"), price = c(6e5, 4e2), as_of = d("2019-12-31"))
fundq <- NULL
y <- data.frame(permco = 7L, as_of = d("2019-12-31"), kind = c("derivative", "stock"), class = c("B", "B"), shares = c(1000, 20), conversion_rate = 1)
y <- .insider_company_shares(con, y, now)
stopifnot(identical(y$economic_shares, c(1.5e6, 20)), all(y$company_shares == 1e9 + 5e5 * 1500))
raw <- raw0

# Joint filers: a person's tiny, newer line does not replace the fund's block, but is flagged.
raw1 <- raw; f1 <- filings
both <- function(person_shares, when) {
  raw <<- rbind(line("21", "STEEL FUND L P", "stock", "COM", "I", 500000, "2019-01-10", filing = "z1"),
    line("22", "BOSS WARREN G", "stock", "COM", "I", person_shares, when, filing = "z2"),
    line("22", "BOSS WARREN G", "stock", "COM", "D", 30000, when, filing = "z3"))
  raw$role_code <<- c("B", "CEO", "CEO")
  filings <<- rbind(sec("B1", "2019-01-10", "c21", "Steel Fund LP", TRUE), sec("B1", "2019-01-10", "c22", "Boss Warren G", TRUE),
    sec("B2", when, "c22", "Boss Warren G", TRUE))
  said <<- NULL
  withCallingHandlers(insider_holdings("TEST", "2019-12-31", con = con),
    warning = function(x) { said <<- c(said, conditionMessage(x)); invokeRestart("muffleWarning") })
}
q1 <- both(400, "2019-08-01"); j <- attr(q1, "judgment_calls")
stopifnot(q1$counted, nrow(j) == 1L, j$fund == "STEEL FUND L P", abs(j$fund_percent - 50) < 1e-9, j$later_filer == "BOSS WARREN G",
  abs(j$total_as_counted - j$total_without_block - 50) < 1e-9, any(grepl("under a tenth", said)), sum(!is.na(q1$review)) == 2L)
q1 <- both(400, "2018-08-01"); stopifnot(nrow(attr(q1, "judgment_calls")) == 0L, all(is.na(q1$review)))      # older: nothing to flag
q1 <- both(100000, "2019-08-01")                                                                             # a fifth: it replaces the fund
stopifnot(!q1$counted[q1$insider_id == "21"], nrow(attr(q1, "judgment_calls")) == 0L, sum(q1$counted) == 2L)
# Blocks that cannot all be real.
imp <- function(...) {
  x <- data.frame(...); n <- nrow(x); x$input_index <- 1L; x$company_shares <- 100; x$counted <- TRUE; x$why_not <- NA_character_
  if (is.null(x$held)) x$held <- "indirect"
  x$held_on <- d(x$when); x$insider <- x$person; .insider_impossible(x)$counted
}
stopifnot(
  identical(imp(person = c("a", "b"), economic_shares = c(64.6, 64.3), entity = c(FALSE, TRUE), when = c("2019-01-01", "2018-01-01")), c(TRUE, FALSE)),
  all(imp(person = c("a", "b"), economic_shares = c(20, 19.9), entity = FALSE, when = "2019-01-01")),             # two founders
  all(imp(person = c("a", "a"), economic_shares = c(57, 34), entity = TRUE, held = c("indirect", "direct"), when = "2019-01-01")),
  identical(imp(person = c("a", "a"), economic_shares = c(70, 58), entity = TRUE, held = c("indirect", "direct"), when = c("2019-01-01", "2019-01-03")), c(TRUE, FALSE)),
  identical(imp(person = c("a", "b"), economic_shares = c(63, 55), entity = TRUE, when = c("2015-01-01", "2019-01-01")), c(FALSE, TRUE)),
  identical(imp(person = c("a", "a", "b"), economic_shares = c(39, 33, 32), entity = TRUE, when = c("2019-01-01", "2017-01-01", "2019-01-01")), c(TRUE, FALSE, TRUE)),
  identical(imp(person = c("GENERAL ATLANTIC A", "GENERAL ATLANTIC B", "STONE"), economic_shares = c(47, 43, 28), entity = TRUE,
    when = c("2019-01-01", "2017-01-01", "2019-01-01")), c(TRUE, FALSE, TRUE)),
  all(imp(person = c("CLAYTON FUND A", "CLAYTON FUND B"), economic_shares = c(31, 18), entity = TRUE, when = "2019-01-01")))  # under 100%: both stay
# One form lists two holdings with no trade, one of them the total: keep the larger.
filings <- f1[0, ]
raw <- rbind(line("31", "PARENT CO INC", "stock", "COM", "I", 7000, "2019-01-10", filing = "y1", code = "8"),
  line("31", "PARENT CO INC", "stock", "COM", "I", 500, "2019-01-10", filing = "y1", code = "8"),
  line("32", "TRADER TOM", "stock", "COM", "D", 900, "2019-01-10", filing = "y2"),
  line("32", "TRADER TOM", "stock", "COM", "D", 300, "2019-01-10", filing = "y2"))
raw$line <- c(1L, 2L, 1L, 2L)
q1 <- suppressWarnings(insider_holdings("TEST", "2019-12-31", con = con))
stopifnot(q1$shares[q1$insider_id == "31"] == 7000, q1$shares[q1$insider_id == "32"] == 300)  # sales: the last balance
# A class CRSP does not trade and Compustat does not count: left out, with a warning.
raw <- rbind(line("33", "FOUNDER SUE", "stock", "COM V", "D", 250000, "2019-01-10", filing = "y3"),
  line("33", "FOUNDER SUE", "stock", "COM", "D", 100000, "2019-01-10", filing = "y4"))
said <- NULL
q1 <- withCallingHandlers(insider_holdings("TEST", "2019-12-31", con = con),
  warning = function(x) { said <<- c(said, conditionMessage(x)); invokeRestart("muffleWarning") })
u <- attr(q1, "uncounted_classes")
stopifnot(nrow(u) == 1L, u$uncounted_shares == 250000, abs(u$percent_as_counted - 10) < 1e-9,
  abs(u$percent_if_they_convert - 28) < 1e-9, any(grepl("not in the company's share count", said)))
raw <- raw1; filings <- f1
# Splits CRSP does not cover: Compustat's factor at the first quarter-end after each date.
k <- data.frame(permno = 70L, datadate = d(c("2014-09-30", "2014-12-31", "2015-03-31")), factor = c(0.1, 0.1, 1))
stopifnot(.insider_early_split(k, 70L, d("2014-08-20"), d("2015-03-03")) == 0.1, .insider_early_split(k, 70L, d("2012-01-01"), d("2015-03-03")) == 1,
  .insider_early_split(k, 71L, d("2014-08-20"), d("2015-03-03")) == 1, .insider_early_split(NULL, 70L, d("2014-08-20"), d("2015-03-03")) == 1)
# CRSP is behind Compustat: only if CRSP has not moved and the two agreed the quarter before.
now <- data.frame(permco = 7L, permno = 70L, so = 1e6, f = 1, class = "", price = 10, as_of = d("2019-12-31"))
y <- data.frame(permco = 7L, as_of = d("2019-12-31"), kind = "stock", class = "", shares = 1000, conversion_rate = 1)
fundq <- data.frame(permco = 7L, day = d("2019-12-31"), datadate = d("2019-09-30"), total = 8.8e5, before = 1.001e6, permno = 70L, so_then = 1e6, f_then = 1)
count <- function() .insider_company_shares(con, y, now)$company_shares
stopifnot(count() == 8.8e5, grepl("1,000,000", .insider_company_shares(con, y, now)$company_shares_note))
fundq$before <- 8.8e5; stopifnot(count() == 1e6)                     # Compustat always differed
fundq$before <- 1.001e6; now$so <- 1.1e6; stopifnot(count() == 1.1e6) # CRSP has moved since
# A company that stopped reporting: the last known count, unless the company is gone.
y <- data.frame(input_index = 1L, as_of = d("2019-12-31"), held_on = d("2016-01-01"), shares_reported = 500, shares = 500, split_factor = 1,
  conversion_rate = 1, company_shares = NA_real_, economic_shares = 500, untraded = NA_real_, company_shares_note = NA_character_)
company <- list(codes = data.frame(input_index = 1L, permco = 7L, cusip6 = "111111"))
fundq <- data.frame(input_index = 1L, gvkey = "001", datadate = d("2016-03-31"), total = 1000, factor = 1, alive = TRUE, newest = FALSE)
z <- .insider_unlisted(con, y, company)
stopifnot(z$company_shares == 1000, grepl("last known Compustat count, 2016-03-31", z$company_shares_note))
fundq$alive <- FALSE; stopifnot(is.na(.insider_unlisted(con, y, company)$company_shares))
fundq <- NULL
# Without SEC records it still works and says so.
query <- .insider_query
.insider_query <- function(con, sql) if (grepl("wrds_forms_reg", sql, fixed = TRUE)) stop("no access") else query(con, sql)
w <- NULL
h2 <- suppressMessages(withCallingHandlers(insider_holdings("TEST", "2019-12-31", con = con),
  warning = function(x) { w <<- c(w, conditionMessage(x)); invokeRestart("muffleWarning") }))
stopifnot(any(grepl("counted twice", w)), nrow(h2) == nrow(h))
# Nothing found
raw <- raw[0, ]
fails(get_insiders("TEST", "2019-12-31", con = con), "No insider forms for 1 of 1")
stopifnot(nrow(suppressWarnings(insider_holdings("TEST", "2019-12-31", con = con))) == 0L)
cat("insiders ok\n")
