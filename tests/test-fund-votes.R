# Run from research-tools. No login: WRDS answers are made up.
source("wrds-hub/R/startup.R")
wrds_load_tools()
fails <- function(expr, pattern) {
  m <- tryCatch({ force(expr); "" }, error = conditionMessage, warning = conditionMessage)
  if (!grepl(pattern, m)) stop("expected '", pattern, "', got '", m, "'")
}
con <- DBI::ANSI(); d <- as.Date; held <- NULL

ballot <- function(fund, series, cik, filing) data.frame(label = "a", company = "A CO", meeting_date = d("2016-06-23"), security_id = "00000110",
  institution_id = 1, institution = "I", fund_id = 1, fund_name = fund, series_id = series, fund_cik = cik, filing = filing, item_id = 1, item = "Merger",
  management = "For", vote = "FOR", shares_voted = NA, shares_loaned = NA, shares_total = NA)
ballots <- rbind(ballot("Series Fund", "S1", 7, NA), ballot("The Growth & Income Fund", NA, NA, "x 0001234567-16-000001"),
  ballot("Twin Fund", NA, 8, NA), ballot("Unknown Fund", NA, 8, NA))
.fund_query <- function(con, sql) {
  sql <- as.character(sql); has <- function(p) grepl(p, sql, fixed = TRUE)
  if (has("voteanalysis_npx")) return(rbind(ballots, ballots[1, ]))
  if (has("wrds_forms")) return(data.frame(accession = "0001234567-16-000001", cik = "8"))
  if (has("crsp_cik_map")) return(data.frame(crsp_fundno = 1:5, comp_cik = c("7", "8", "8", "8", "8"), series_cik = c("S1", NA, NA, NA, NA)))
  if (has("crsp_portno_map")) return(data.frame(crsp_fundno = 1:5, crsp_portno = c(101, 102, 103, 104, 105), begdt = d("2010-01-01"), enddt = d(c(NA, NA, NA, NA, "2012-01-01"))))
  if (has("fund_names")) return(data.frame(crsp_fundno = 1:5, fund_name = c("T: Series Fund", "Trust: Growth and Income; Class A", "Twin Fund", "Twin", "Unknown"),
    chgdt = d("2010-01-01"), chgenddt = d(NA)))
  if (has("SELECT DISTINCT crsp_portno, report_dt")) return(data.frame(crsp_portno = c(101, 102), report_dt = d("2016-03-31")))
  held
}
v <- get_fund_votes("000001", "2016-06-23", con = con)
stopifnot(nrow(v) == 4, v$fund_cik[2] == 8, v$cik_source[2] == "SEC filing", v$cik_source[1] == "ISS", v$filing[2] == "0001234567-16-000001")
fails(get_fund_votes("12", "2016-06-23", con = con), "CUSIP")
got <- tryCatch(get_fund_votes(c("000001", "000002"), "2016-06-23", label = c("a", "b"), con = con), message = conditionMessage)
stopifnot(grepl("No fund votes found for: b", got))
l <- link_fund_portfolios(v, con)
# One by series, one by name in its trust, one with two possible portfolios, one whose portfolio had ended.
stopifnot(identical(unname(l$crsp_portno), c(101, 102, NA, NA)), identical(unname(l$link), c("series", "trust and name", "more than one portfolio", NA)))
fails(link_fund_portfolios(v["label"], con), "fund_name")

# Two copies of a line: keep the newest. Reported but not held: 0. No report: NA.
held <- data.frame(crsp_portno = 101, report_dt = d("2016-03-31"), permno = 5, cusip = "00000110", security_rank = 1, security_name = "A", eff_dt = d(c("2016-04-20", "2016-05-20")), nbr_shares = c(10, 12))
p <- fund_positions(c(101, 102, 103), 5, "2016-03-31", con)
stopifnot(identical(p$shares, c(12, 0, NA)), is.null(dim(p$shares)))
held <- held[0, ]
stopifnot(identical(fund_positions(c(101, 103), 5, "2016-03-31", con)$shares, c(0, NA)), nrow(fund_positions(NA, 5, "2016-03-31", con)) == 0)
cat("fund votes: all checks passed\n")
