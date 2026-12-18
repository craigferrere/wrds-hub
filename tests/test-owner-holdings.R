# Run from research-tools. No login: WRDS answers are made up.
source("wrds-hub/R/startup.R")
wrds_load_tools()
fails <- function(expr, pattern) {
  m <- tryCatch({ force(expr); "" }, error = conditionMessage, warning = conditionMessage)
  if (!grepl(pattern, m)) stop("expected '", pattern, "', got '", m, "'")
}
con <- DBI::ANSI(); d <- as.Date
ME <- "0000000009"; FUND <- "0000000010"; OTHER <- "0000000011"

# Made-up filings. Company 1 = A CO, and so on.
form <- function(acc, form, filed, issuer, company, people) data.frame(accession = acc, form = form, filed = d(filed), issuer_cik = issuer, company = company, people = people)
forms <- rbind(
  form("a", "4", "2019-10-01", "0000000101", "A CO", paste(ME, FUND)),
  form("b", "4", "2015-02-01", "0000000102", "B CO", paste(ME, FUND)),
  form("c", "4", "2014-01-01", "0000000103", "C CO", ME),
  form("e", "SC 13D", "2019-06-01", "0000000104", "E CO", paste(ME, FUND, OTHER)),
  form("f", "SC 13D/A", "2019-08-01", "0000000104", "E CO", paste(ME, FUND)),
  form("g", "4", "2019-03-01", "0000000105", "GONE CO", ME),
  form("h", "4", "2018-12-01", "0000000106", "OLD NAME", ME),
  form("i", "4", "2019-11-01", "0000000107", "NEW NAME", ME))
names_ <- c("0000000009" = "SMITH ANN B", "0000000010" = "BIG FUND LP", "0000000011" = "STRANGER LLC")
permco <- c("0000000101" = 1L, "0000000102" = 2L, "0000000103" = 3L, "0000000104" = 4L, "0000000105" = 5L, "0000000106" = 6L, "0000000107" = 6L)
found <- data.frame(owner_cik = c(ME, ME, "0000000099"), owner = c("SMITH ANN B", "SMITH ANN", "SMITHSON ANN"), filings = c(8, 2, 5),
  first_filed = d(c("2014-01-01", "2010-01-01", "2012-01-01")), last_filed = d(c("2019-11-01", "2011-01-01", "2013-01-01")))
now13 <- data.frame(owner_cik = FUND, rdate = d("2019-12-31"), form = c("13F-HR", "13F-HR", "13F-HR/A"), fname = c("q1", "q1", "q2"), filed = d(c("2020-02-14", "2020-02-14", "2020-02-20")),
  cusip6 = c("000001", "000009", "000008"), name = c("A CO", "ONLY IN 13F", "ADDED LATER"), shares = c(490, 70, 5), kind = c(NA, NA, "NEW HOLDINGS"))
past13 <- data.frame(owner_cik = FUND, rdate = d("2016-03-31"), form = "13F-HR", fname = "p1", filed = d("2016-05-14"), cusip6 = "000002", name = "B CO", shares = 300, kind = NA)
own_13f <- FALSE; crsp_end <- "2024-12-31"; market_day <- NULL
.insider_query <- function(con, sql) {
  sql <- as.character(sql); has <- function(p) grepl(p, sql, fixed = TRUE)
  ids <- function(v) v[vapply(v, function(k) grepl(paste0("'", k, "'"), sql, fixed = TRUE), NA)]
  if (has("last_day FROM")) return(data.frame(last_day = d(crsp_end)))
  if (has("LIKE")) return(found)
  if (has("r.regrole IN ('ISSUER', 'SUBJECT COMPANY')")) {
    x <- forms[grepl(ids(c(ME, FUND)), forms$people), ]
    day <- d(regmatches(sql, regexpr("AND '[0-9-]{10}' AND r.regcik", sql)) |> substr(6, 15))
    x <- x[x$filed <= day, ]
    return(cbind(x[c("accession", "form", "filed")], fname = paste0("edgar/data/", x$accession), x[c("issuer_cik", "company")]))
  }
  if (has("regrole IN ('REPORTING OWNER', 'FILED BY')")) {
    x <- forms[forms$accession %in% ids(forms$accession), ]
    return(do.call(rbind, lapply(seq_len(nrow(x)), function(i) { k <- strsplit(x$people[i], " ")[[1L]]; data.frame(accession = x$accession[i], owner_cik = k, owner = unname(names_[k]), filed = x$filed[i]) })))
  }
  if (has("wrds_13f_holdings WHERE cik IN")) {
    k <- ids(c(FUND, if (own_13f) ME)); return(data.frame(owner_cik = k, last = rep(d("2019-12-31"), length(k))))
  }
  if (has("wrds_13f_link")) return(data.frame(owner_cik = character(), mgrno = numeric()))
  if (has("wrds_13f_holdings h")) return(if (has("h.rdate BETWEEN")) past13 else now13)
  if (has("comp.company")) { k <- ids(names(permco)); return(data.frame(cik = k, gvkey = paste0("00", substr(k, 7, 10)), permco = unname(permco[k]))) }
  if (has("AS cusip6, permco")) return(if (has("IN ('00000")) data.frame(cusip6 = "000009", permco = 9L) else data.frame(cusip6 = sprintf("%06d", 1:6), permco = 1:6))
  if (has("array_agg")) market_day <<- regmatches(sql, regexpr("(?<=AND ')[0-9-]{10}(?=' AND m.shrout)", sql, perl = TRUE))
  if (has("array_agg")) return(data.frame(permco = c(1:4, 5:6, 9L), crsp_name = c(LETTERS[1:6], "ONLY IN 13F INC"), last_day = d("2020-01-01"), first_day = d("2000-01-01"),
    outstanding = c(1000, 1000, 1000, 1000, NA, 1000, 1000)))
  if (has("LATERAL")) return(data.frame(k = integer(), before = numeric(), after = numeric()))
  stop("unexpected query: ", substr(sql, 1, 300))
}
asked <- NULL; sold <- TRUE
insider_holdings <- function(ids, date, look_back, id_type, proxy_check, con) {
  asked <<- ids
  h <- data.frame(id = c("000101", "000101", "000101", "000103", "000105", "000106", "000107"), insider = c("BIG FUND LP", "SMITH ANN B", "SOMEONE ELSE", "SMITH ANN B", "SMITH ANN B", "SMITH ANN B", "SMITH ANN B"),
    owner_cik = c(FUND, ME, OTHER, ME, ME, ME, ME), accession = c("a", "a", "zz", "c", "g", "h", "i"), insider_id = c("2", "1", "3", "1", "1", "1", "1"),
    shares = c(500, 500, 900, 40, 60, 10, 20), counted = c(TRUE, FALSE, TRUE, TRUE, TRUE, TRUE, TRUE), why_not = c(NA, "same block as BIG FUND LP", rep(NA, 5)), held = c("direct", "indirect", "direct", rep("direct", 4)),
    held_on = d(c("2019-09-30", "2019-09-30", "2019-01-01", "2014-01-01", "2019-03-01", "2018-12-01", "2019-11-01")), role = "Director", filed_with = c("SMITH ANN B", "BIG FUND LP", rep(NA, 5)), review = NA_character_)
  h$economic_shares <- h$shares; h$percent <- h$shares / 10; h$company_shares <- 1000
  h$input_index <- match(h$id, ids)
  h <- h[!is.na(h$input_index), ]
  z <- data.frame(id = "000102", owner_cik = ME, accession = "b", insider_id = "1", held_on = d("2015-02-01"), acquired_disposed = if (sold) "disposed" else NA, role = "director"); z$input_index <- match(z$id, ids)
  attr(h, "zero") <- z[!is.na(z$input_index), ]
  h
}
page <- function(person, percent, shares) data.frame(person = person, percent = percent, shares = shares)
.sched_fetch <- function(con, want) list(e = list(rows = page("Ann B. Smith", 9, 90), about = list(event = d("2019-05-28"))),
  f = list(rows = rbind(page("Big Fund, L.P.", 30, 300), page("Ann B. Smith", 12, 120)), about = list(event = d("2019-07-30"))))

# Names
x <- find_owner("Ann Smith", con)
stopifnot(nrow(x) == 1L, x$owner_cik == ME, x$filings == 10L, x$owner == "SMITH ANN B", x$first_filed == d("2010-01-01")) # SMITHSON is not SMITH
fails(find_owner(c("a", "b"), con), "one name")
fails(find_owner(".", con), "two letters")
stopifnot(.owner_choose(con, 9) == ME, .owner_choose(con, "0000000009") == ME, .owner_choose(con, "Ann Smith") == ME)
found <- rbind(found, transform(found[1L, ], owner_cik = "0000000098", owner = "SMITH ANN Q", filings = 1))
fails(.owner_choose(con, "Ann Smith"), "2 owners fit")
.wrds_can_ask <- function() TRUE; .wrds_ask <- function(q) "2"
invisible(capture.output(stopifnot(.owner_choose(con, "Ann Smith") == "0000000098")))
.wrds_ask <- function(q) ""; invisible(capture.output(fails(.owner_choose(con, "Ann Smith"), "No owner chosen")))

# Everything together
o <- suppressMessages(owner_holdings(9, "2019-12-31", con = con))
at <- function(v) o[match(v, o$company), ]
stopifnot(!anyDuplicated(o$company), all(o$owner == "SMITH ANN B"))
# The owner's line and the fund's are one block, and a stranger's holding is not hers. The 13F is newer.
stopifnot(at("A CO")$insider_shares == 500, at("A CO")$shares == 490, at("A CO")$source == "13F", at("A CO")$status == "current", at("A CO")$percent == 49,
  grepl("BIG FUND", at("A CO")$co_reporters))
# Newest insider form shows none, and the fund's 13F dropped it.
stopifnot(at("B CO")$status == "probably sold", grepl("2016-03-31", at("B CO")$why), at("B CO")$shares == 0)
# Old form, never in a 13F: not proof of anything.
stopifnot(at("C CO")$status == "unclear", at("C CO")$shares == 40)
# 13D: the newest filing, and the owner's own page rather than the group's largest.
stopifnot(at("E CO")$schedule_percent == 12, at("E CO")$schedule_group_percent == 30, at("E CO")$schedule_form == "SC 13D/A", at("E CO")$status == "current", at("E CO")$source == "13D/13G")
stopifnot(at("GONE CO")$status == "company gone", is.na(at("GONE CO")$percent))
# Two SEC numbers, one company: asked for once, under the newest.
stopifnot("NEW NAME" %in% o$company, !"OLD NAME" %in% o$company, "000107" %in% asked, !"000106" %in% asked)
# Stocks only in the 13F, including an amendment that adds to it. CRSP's name if there is one.
stopifnot(at("ONLY IN 13F INC")$shares == 70, at("ONLY IN 13F INC")$percent == 7, at("ADDED LATER")$shares == 5)
# The fund is on most of her forms; the stranger only on one.
stopifnot(attr(o, "filers_13f")$owner_cik == FUND, setequal(attr(o, "co_reporters")$owner_cik, c(ME, FUND, OTHER)))
# Her own 13F, if she files one, is the only one used.
own_13f <- TRUE
stopifnot(attr(suppressMessages(owner_holdings(9, "2019-12-31", con = con)), "filers_13f")$owner_cik == ME)
own_13f <- FALSE
# Without 13F
n <- suppressMessages(owner_holdings(9, "2019-12-31", include_13f = FALSE, con = con))
stopifnot(all(is.na(n$f13_shares)), n$shares[n$company == "A CO"] == 500, n$source[n$company == "A CO"] == "insider forms", n$status[n$company == "B CO"] == "probably sold", !"ADDED LATER" %in% n$company)
# A first form that lists no shares is not a sale.
sold <- FALSE; n <- suppressMessages(owner_holdings(9, "2019-12-31", include_13f = FALSE, con = con)); stopifnot(n$status[n$company == "B CO"] == "none reported")
# Officers and directors are trusted for two years, other owners for one.
now <- function(role, when) .owner_status(data.frame(insider_newest = d(when), insider_shares = 5, insider_percent = 1, insider_roles = role, insider_sold = NA, insider_note = "", schedule_date = d(NA),
  schedule_shares = NA_real_, schedule_percent = NA_real_, schedule_note = "", f13_date = d(NA), f13_shares = NA_real_, f13_last_listed = d(NA), trading = TRUE, outstanding = 100), d("2019-12-31"))$status
stopifnot(now("director", "2018-06-01") == "current", now("owner of more than 10%", "2018-06-01") == "unclear", now("owner of more than 10%", "2019-06-01") == "current", now("director", "2017-06-01") == "unclear")
# A date after CRSP's last day uses that day.
crsp_end <- "2019-10-31"; n <- suppressMessages(owner_holdings(9, "2019-12-31", include_13f = FALSE, con = con)); stopifnot(market_day == "2019-10-31"); crsp_end <- "2024-12-31"
# An owner whose only lines are zero.
keep <- forms; forms <- forms[forms$accession == "b", ]; n <- suppressMessages(owner_holdings(9, "2019-12-31", include_13f = FALSE, con = con))
stopifnot(nrow(n) == 1L, n$company == "B CO", n$shares == 0); forms <- keep
# Filings after the date are not used.
e <- suppressMessages(owner_holdings(9, "2019-07-01", include_13f = FALSE, con = con))
stopifnot(!"f" %in% attr(e, "filings")$accession, e$schedule_percent[e$company == "E CO"] == 9)
forms <- forms[0, ]; fails(owner_holdings(9, "2019-12-31", include_13f = FALSE, con = con), "")
cat("owner holdings ok\n")
