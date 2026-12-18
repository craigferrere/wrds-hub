# Run from research-tools. No login: WRDS answers and filings are made up.
source("wrds-hub/R/startup.R")
wrds_load_tools()
fails <- function(expr, pattern) {
  m <- tryCatch({ force(expr); "" }, error = conditionMessage, warning = conditionMessage)
  if (!grepl(pattern, m)) stop("expected '", pattern, "', got '", m, "'")
}
con <- DBI::ANSI(); d <- as.Date

# Numbers and percents as printed
num <- function(...) vapply(c(...), .sched_number, 1, USE.NAMES = FALSE)
stopifnot(identical(num("1,234,567", "-0-", "None", "1,234,5671", "6,437,000 (See Item 5)", "1,735, 000"), c(1234567, 0, 0, 1234567, 6437000, 1735000)),
  is.na(.sched_number("")), is.na(.sched_number(NA)))
pct <- function(...) vapply(c(...), .sched_percent, 1, USE.NAMES = FALSE)
stopifnot(identical(pct("28.4%", "(11) 6.2% (See Item 5)", "approximately 5 percent", "0", "12,5%", "47.1"), c(28.4, 6.2, 5, 0, 12.5, 47.1)), is.na(.sched_percent("See Item 5")))
name <- function(x) .sched_clean_name(x)
stopifnot(name("Jane Doe SSN") == "Jane Doe", name("Gabelli Funds, LLC I.D. NO. 13-4044523") == "Gabelli Funds, LLC",
  name("S.S. or I.R.S. Identification Nos. of Above Persons Big Fund, L.P.") == "Big Fund, L.P.", name("Not Applicable Smith") == "Smith", name("1 Harris Hudson") == "Harris Hudson",
  is.na(name("7) Sole Voting Power 250,000")))

page <- function(who, sole, shared, total, percent, row = "Row (11)", type = "IN") paste0("CUSIP No. 111111108\n1 NAME OF REPORTING PERSON\n  ", who,
  "\n2 CHECK THE APPROPRIATE BOX IF A MEMBER OF A GROUP (a) [ ] (b) [ ]\n3 SEC USE ONLY\n4 SOURCE OF FUNDS\nOO\n6 CITIZENSHIP\nUSA\n7 SOLE VOTING POWER\n ", sole,
  "\n8 SHARED VOTING POWER\n ", shared, "\n9 SOLE DISPOSITIVE POWER\n ", sole, "\n10 SHARED DISPOSITIVE POWER\n ", shared,
  "\n11 AGGREGATE AMOUNT BENEFICIALLY OWNED BY EACH REPORTING PERSON\n ", total, "\n12 CHECK BOX IF THE AGGREGATE AMOUNT IN ROW (11) EXCLUDES CERTAIN SHARES [ ]",
  "\n13 PERCENT OF CLASS REPRESENTED BY AMOUNT IN ", row, "\n ", percent, "\n14 TYPE OF REPORTING PERSON\n ", type, "\n")
filing <- function(..., subject = "TARGET INC", cik = "0000000111", by = "0000000999", form = "SC 13D", event = "March 5, 2019") paste0(
  "<SEC-DOCUMENT>\n<SEC-HEADER>\nFORM TYPE: ", form, "\nSUBJECT COMPANY:\n\n\tCOMPANY DATA:\n\t\tCOMPANY CONFORMED NAME:\t", subject, "\n\t\tCENTRAL INDEX KEY:\t", cik,
  "\n\nFILED BY:\n\n\tCOMPANY DATA:\n\t\tCOMPANY CONFORMED NAME:\tBIG FUND LP\n\t\tCENTRAL INDEX KEY:\t", by, "\n</SEC-HEADER>\n<TEXT>\nSCHEDULE 13D\nTarget Inc\n(Name of Issuer)\n",
  "Common Stock\n(Title of Class of Securities)\n111111108\n(CUSIP Number)\n", event, "\n(Date of Event which Requires Filing of this Statement)\n", ..., "Item 1. Security and Issuer\n</TEXT>")

# The usual cover pages
two <- .sched_read(filing(page("Big Fund, L.P.", "0", "4,000,000", "4,000,000 (1)", "40.0%(2)", type = "PN"), page("Ann Smith", "500,000", "4,000,000", "4,500,000", "45.0%")))
stopifnot(identical(two$rows$person, c("Big Fund, L.P.", "Ann Smith")), identical(two$rows$percent, c(40, 45)), identical(two$rows$shares, c(4e6, 4.5e6)),
  identical(two$rows$sole_vote, c(0, 5e5)), identical(two$rows$shared_sell, c(4e6, 4e6)), identical(two$rows$person_type, c("PN", "IN")),
  two$about$event == d("2019-03-05"), two$about$title == "Common Stock", two$about$cusip == "111111108", is.na(two$quote))
# No row number in the label: the percent keeps all its digits. "Row 11" is not a percent.
stopifnot(.sched_read(filing(page("Ann Smith", "1,000", "0", "1,000", "24.4%", row = "Row")))$rows$percent == 24.4,
  .sched_read(filing(page("Ann Smith", "1,000", "0", "1,000", "6%", row = "Row 11")))$rows$percent == 6)
# An exit, and a lost space
stopifnot(identical(unlist(.sched_read(filing(page("Ann Smith", "-0-", "None", "0", "0%")))$rows[c("shares", "percent")], use.names = FALSE), c(0, 0)),
  .sched_read(gsub("AGGREGATE AMOUNT BENEFICIALLY", "AGGREGATEAMOUNT BENEFICIALLY", filing(page("Ann Smith", "1,000", "0", "1,000", "5.5%"))))$rows$shares == 1000)
# Nothing on the cover: keep a sentence
none <- .sched_read(filing("Item 5. Interest. The fund beneficially owns 1,000,000 shares, or 10.5% of the class outstanding. "))
stopifnot(is.null(none$rows), grepl("10.5%", none$quote))
# Forms with numbered items only: 13D and 13G number them differently.
item <- .sched_read(filing("Item 1: Reporting Person - FMR Corp. Item 4: Delaware Item 7: 100 Item 8: 0 Item 9: 311,800 Item 10: 0 Item 11: 311,800 Item 13: 4.28%\n"))$rows
g <- .sched_read(filing("Item 1: Reporting Person - FMR LLC Item 4: Delaware Item 5: 1,535,209 Item 6: 0 Item 7: 3,459,997 Item 8: 0 Item 9: 3,459,997 Item 11: 7.548% Item 12: HC\n", form = "SC 13G"))$rows
stopifnot(item$person == "FMR Corp.", item$shares == 311800, item$percent == 4.28, g$person == "FMR LLC", g$shares == 3459997, g$percent == 7.548, g$sole_vote == 1535209)
four <- "Item 2(a): Name of Person Filing BECKER INC. Item 2(b): Address X Item 4: Ownership 4(a): Amount Beneficially Owned: 2,365,376 4(b): Percent of Class 5.17% 4(c): Number\n"
stopifnot(.sched_read(filing(four, form = "SC 13G"))$rows$percent == 5.17)
# The SEC's data format, from December 2024
new <- paste0("<SEC-HEADER>\n</SEC-HEADER>\n<FILENAME>primary_doc.xml\n<TEXT>\n", paste(c("Common Stock", "01/12/2026", "111111108", "0000000777", "Big Fund, LLC", "b", "AF", "N", "DE",
  "0", "4824469.00", "0", "4824469.00", "4824469.00", "N", "9.1", "IA", "OO", "0000000778", "Ann Smith", "b", "AF", "N", "X1", "10", "4824469.00", "10", "4824469.00", "4824479.00", "N", "9.2", "IN"), collapse = "\n"), "\n</TEXT>")
z <- .sched_read(new)
stopifnot(identical(z$rows$person, c("Big Fund, LLC", "Ann Smith")), identical(z$rows$percent, c(9.1, 9.2)), identical(z$rows$sole_vote, c(0, 10)), z$about$event == d("2026-01-12"))

# From ID to owners
texts <- c(
  a = filing(page("Big Fund, L.P.", "0", "3,000,000", "3,000,000", "30.0%", type = "PN"), event = "March 5, 2015"),
  b = filing(page("Big Fund, L.P.", "4,000,000", "0", "4,000,000", "40.0%", type = "PN"), page("Ann Smith", "1,000,000", "0", "1,000,000", "10.0%")),
  c = filing("No numbers here. "),
  e = filing(page("Ann Smith", "900,000", "0", "900,000", "9.0%"), by = "0000000888"),
  f = filing(page("Target Inc", "77", "0", "77", "77.0%"), subject = "OTHER CO", cik = "0000000222"),
  h = filing(page("Bo Jones", "300,000", "0", "300,000", "3.0%"), by = "0000000777"),
  i = filing(page("Typo Pat", "90,000,000", "0", "90,000,000", "6.0%"), by = "0000000666"))
forms <- data.frame(cik = "0000000111", accession = names(texts), form = c("SC 13D", "SC 13D/A", "SC 13D/A", "SC 13D", "SC 13D", "SC 13D/A", "SC 13G"),
  fdate = d(c("2015-03-10", "2019-03-06", "2019-06-01", "2016-01-01", "2017-01-01", "2018-06-01", "2018-07-01")), fname = paste0("edgar/data/", names(texts), ".txt"))
asked <- character()
.insider_companies <- function(con, ask) {
  ask <- ask[ask$key == "TEST", ]
  list(codes = NULL, ciks = data.frame(input_index = ask$input_index, cik = rep("0000000111", nrow(ask))), names = character())
}
.insider_query <- function(con, sql) {
  sql <- as.character(sql); asked <<- c(asked, sql)
  if (grepl("wrds_forms", sql, fixed = TRUE)) {
    x <- forms[vapply(forms$form, function(f) grepl(paste0("'", f, "'"), sql, fixed = TRUE), NA), ]
    names(x)[names(x) == "fdate"] <- "filed"
    return(x)
  }
  keep <- vapply(names(texts), function(a) grepl(paste0("'", a, "'"), sql, fixed = TRUE), NA)
  data.frame(accession = names(texts)[keep], filing = unname(texts[keep]))
}
# A wrong link to another company is dropped; a link Compustat shares, or with the company's name, is kept.
mine <- .insider_query
.insider_query <- function(con, sql) if (grepl("wciklink", sql)) data.frame(cusip6 = "111111", cik = c("0000000111", "0000000112", "0000000113", "0000000114"),
  coname = c("OLD NAME", "TEST INC /DE/", "TIMBER CO", "T E S T INC")) else data.frame(permco = 7L, name = "TEST INC")
company <- list(codes = data.frame(input_index = 1L, permco = 7L, cusip6 = "111111"), sure = data.frame(input_index = 1L, cik = "0000000111"),
  ciks = data.frame(input_index = 1L, cik = c("0000000111", "0000000112", "0000000113", "0000000114")))
stopifnot(identical(.sched_drop_strangers(con, company)$cik, c("0000000111", "0000000112", "0000000114")))
company$ciks <- company$ciks[3L, ]
stopifnot(nrow(.sched_drop_strangers(con, company)) == 1L)                    # the only one there is
.insider_query <- mine
quiet <- function(...) suppressMessages(...)
x <- quiet(get_13d("TEST", "2019-12-31", 10, con = con))
stopifnot(setequal(x$accession, c("a", "b", "c", "e", "h")), x$status[x$accession == "c"] == "not read", x$owner[x$accession == "c"] == "BIG FUND LP", sum(x$accession == "b") == 2L,
  all(x$filed <= d("2019-12-31")), all(diff(x$filed) <= 0), attr(x, "coverage")$filings == 5L, all(startsWith(x$url, "https://www.sec.gov/Archives/edgar/data/")))
stopifnot(!"f" %in% x$accession)                                              # the company filed about someone else
stopifnot(!"b" %in% quiet(get_13d("TEST", "2018-12-31", 10, con = con))$accession, # not yet filed
          !"a" %in% quiet(get_13d("TEST", "2019-12-31", 2, con = con))$accession)  # too old
stopifnot("i" %in% quiet(get_13d("TEST", "2019-12-31", 10, forms = c("13D", "13G"), con = con))$accession,
          identical(unique(quiet(get_13d("TEST", "2019-12-31", 10, forms = "13g", con = con))$accession), "i"))
stopifnot(any(grepl("0000000111", asked)), nrow(quiet(get_13d("111", "2019-12-31", 10, id_type = "cik", con = con))) == nrow(x))
fails(get_13d("TEST", "2019-12-31", forms = "13F", con = con), "\"13D\", \"13G\"")
fails(get_13d("NOPE", "2019-12-31", con = con), "Could not search for NOPE")
check <- quiet(get_13d("TEST", "2019-12-31", 10, forms = c("13D", "13G"), con = con))
stopifnot(grepl("do not fit", check$check[check$accession == "i"]), all(check$check[check$accession == "b"] == "ok"))

# Each filer's newest report. A newer filing without numbers does not hide it, and is mentioned.
o <- quiet(owners_13d("TEST", "2019-12-31", con = con))
big <- o[o$accession == "b", ]
stopifnot(nrow(o) == 3L, big$owner == "Big Fund, L.P.", big$percent == 40, big$percent_at_most == 50, big$current, big$people == 2L,
  grepl("1 newer filing", big$note), grepl("percent_at_most", big$note))
stopifnot(!o$current[o$accession == "e"], grepl("also appears in a newer filing: Big Fund", o$note[o$accession == "e"]), # Ann Smith again
  !o$current[o$accession == "h"], grepl("below 5%", o$note[o$accession == "h"]))
stopifnot(nrow(suppressWarnings(owners_13d("NOPE", "2019-12-31", con = con))) == 0L, "percent" %in% names(suppressWarnings(owners_13d("NOPE", "2019-12-31", con = con))))
cat("schedule 13d ok\n")
