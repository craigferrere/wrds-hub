# Pure fixtures and a mocked DBI connection: no authentication or network.
source("wrds-hub/R/startup.R")
wrds_load_tools()
library(DBI)

# Ranking combines name aliases and identifier hits while preserving issuers.
headers <- data.frame(gvkey = c("001690", "099999"),
  conm = c("APPLE INC", "APPLE HOSPITALITY REIT INC"), cik = c("0000320193", "0099999999"))
securities <- data.frame(gvkey = "001690", ticker = "AAPL", secstat = "A", cusip = "037833100", isin = "US0378331005")
candidates <- .wrds_id_candidates(list(headers, securities), "Apple", 5L)
stopifnot(candidates$candidate_id[[1L]] == "gvkey:001690", nrow(candidates) == 2L)
by_ticker <- .wrds_id_candidates(list(headers, securities), "AAPL", 5L)
stopifnot(by_ticker$candidate_id[[1L]] == "gvkey:001690",
          by_ticker$match_evidence[[1L]] == "ticker match")

# Intersect the vendor interval with CCM; discard disjoint chains and keep open ends.
spec <- .wrds_id_registry()$ibes
links <- data.frame(permno = c(14593,14593,14593), ticker = c("AAPL", "OLD", "FUTURE"),
  ncusip = "03783310", score = c(1,6,1),
  sdate = as.Date(c("2000-01-01", "1980-01-01", "2020-01-01")),
  edate = as.Date(c(NA, "1985-01-01", NA)))
bridges <- data.frame(lpermno = 14593, linkdt = as.Date("1990-01-01"),
                      linkenddt = as.Date("2010-12-31"), linktype = "LC", linkprim = "P")
evidence <- .wrds_id_evidence(links, spec, "gvkey:001690", bridges)
stopifnot(!any(evidence$identifier %in% c("OLD", "FUTURE")),
          all(evidence$valid_to == as.Date("2010-12-31")),
          any(grepl("score=1", evidence$quality_flags, fixed=TRUE)))
bridges$linkenddt <- as.Date(NA)
evidence <- .wrds_id_evidence(links[1,], spec, "gvkey:001690", bridges)
stopifnot(all(is.na(evidence$valid_to)))
header_ids <- .wrds_id_evidence(headers[1,], .wrds_id_registry()$company, "gvkey:001690")
stopifnot("0000320193" %in% header_ids$identifier,
          all(header_ids$date_basis == "undated/current vendor record"))

# Real SQL generation: test safe quoting, date constraints, and raw CCM dates.
methods::setClass("WrdsIdTestConnection", contains = "DBIConnection")
sql_calls <- character()
methods::setMethod("dbGetQuery", c("WrdsIdTestConnection", "character"),
  function(conn, statement, ...) {
    sql_calls <<- c(sql_calls, statement)
    if (statement == "SHOW statement_timeout") return(data.frame(statement_timeout = "0"))
    if (grepl("set_config", statement, fixed=TRUE)) return(data.frame(set_config="0"))
    data.frame()
  })
con <- methods::new("WrdsIdTestConnection")
invisible(wrds_link_ccm_history(con, gvkey="x' OR TRUE --", as_of="2020-01-01"))
last_sql <- utils::tail(sql_calls,1)
stopifnot(grepl("x'' OR TRUE --",last_sql,fixed=TRUE),
          grepl('"linkenddt" IS NULL',last_sql,fixed=TRUE),
          !grepl("coalesce",last_sql,ignore.case=TRUE))

# Full orchestration with fixture tables, including a failed optional vendor.
original_fetch <- .wrds_id_fetch
.wrds_id_fetch <- function(con, schema, table, fields="*", where="TRUE",
                           as_of=NULL, start=NULL, end=NULL, limit=NULL, order=NULL) {
  if (table == "company") return(headers)
  if (table == "security") return(data.frame(gvkey="001690",tic="AAPL",
                                            cusip="037833100",isin="US0378331005"))
  if (table == "stocknames_v2") return(data.frame(permno=14593,permco=7,
    issuernm="APPLE COMPUTER INC",ticker="AAPL",cusip="03783310",
    namedt=as.Date("1980-01-01"),nameenddt=as.Date(NA)))
  if (table == "ccmxpf_lnkhist") {
    rows <- data.frame(gvkey=c("001690", "999999"),lpermno=14593,
      lpermco=7,liid="01",linkdt=as.Date(c("1980-01-01", "1950-01-01")),
      linkenddt=as.Date(c(NA, "1970-01-01")),linktype="LC",linkprim="P")
    # Reverse discovery sees both links; only one overlaps the name record.
    if (grepl('"gvkey" IN', where, fixed=TRUE)) return(rows[1,])
    return(rows)
  }
  if (table == "ibcrsphist") return(links[1,])
  if (table == "fscrsplink") stop("fixture: permission denied")
  data.frame()
}
result <- get_identifiers("Apple",con=con,include_global=FALSE,
  sources=c("company","security","crsp_names","ccm","ibes","factset"),max_candidates=1)
stopifnot(inherits(result,"wrds_identifiers"), nrow(result$candidates)==1L,
          result$candidates$gvkey[[1L]]=="001690",
          all(c("gvkey","cik","permno","permco","isin","ibes_ticker") %in% result$identifiers$identifier_type),
          any(result$diagnostics$status=="unavailable/error"),
          !"999999" %in% result$discovery$crsp_names$gvkey,
          all(result$identifiers$candidate_id=="gvkey:001690"),
          utils::tail(sql_calls,1)=="SELECT set_config('statement_timeout', $1, false)")
.wrds_id_fetch <- original_fetch
stopifnot(inherits(try(get_identifiers("",con=con),silent=TRUE),"try-error"),
          inherits(try(get_identifiers("Apple",con=con,max_rows=0),silent=TRUE),"try-error"))
empty <- get_identifiers("No such company",con=con,include_global=FALSE,fuzzy=FALSE)
stopifnot(nrow(empty$candidates)==0L, nrow(empty$identifiers)==0L)
cat("PASS: candidate ranking, ambiguity, leading zeroes, SQL quoting, date intersections, open ends, complete pipeline, optional-source errors, empty results.\n")
