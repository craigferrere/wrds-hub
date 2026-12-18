# How mutual funds voted, and what they held.
#
#   votes <- get_fund_votes("779287", "2016-06-23")       ballots from ISS (Form N-PX)
#   votes <- link_fund_portfolios(votes)                  adds the CRSP portfolio number
#   fund_positions(votes$crsp_portno, 13134, "2016-03-31") shares each portfolio held

.fund_query <- function(con, sql) DBI::dbGetQuery(con, sql)

# `item` is ISS's code for the vote: M0405 is "Approve Merger Agreement"; NULL keeps every item.
get_fund_votes <- function(ids, date, label = NULL, item = "M0405", con = wrds_start(reference = FALSE)) {
  ids <- substr(toupper(trimws(as.character(ids))), 1L, 6L)
  date <- rep_len(as.Date(date), length(ids))
  if (any(!grepl("^[A-Z0-9*@#]{6}$", ids)) || anyNA(date)) stop("Give a CUSIP and a meeting date for each company.", call. = FALSE)
  label <- if (is.null(label)) as.character(seq_along(ids)) else rep_len(as.character(label), length(ids))
  values <- glue::glue_sql("({label}::text, {date}::date, {ids}::text)", .con = con)
  only <- if (is.null(item)) DBI::SQL("") else glue::glue_sql("WHERE n.issagendaitemid IN ({item*})", .con = con)
  # The CUSIP finds ISS's company number; that number also finds ballots filed under another ID or name.
  x <- .fund_query(con, glue::glue_sql("
    WITH k(label, d, c) AS (VALUES {DBI::SQL(paste(values, collapse = ', '))}),
    co AS (SELECT DISTINCT k.label, k.d, n.companyid FROM iss_va_mf.voteanalysis_npx n
           JOIN k ON n.meetingdate = k.d AND (left(n.securityid, 6) = k.c OR substr(n.securityid, 3, 6) = k.c))
    SELECT co.label, n.companyname AS company, n.meetingdate AS meeting_date, n.securityid AS security_id,
           n.institutionid AS institution_id, n.institutionname AS institution, n.fundid AS fund_id, n.fundname AS fund_name,
           n.seriesid AS series_id, n.fundcik AS fund_cik, n.npxfileid AS filing, n.itemonagendaid AS item_id,
           n.itemdesc AS item, n.mgtrec AS management, upper(n.fundvote) AS vote, n.sharesvoted AS shares_voted,
           n.sharesonloan AS shares_loaned, n.totalsharesvoted AS shares_total
    FROM co JOIN iss_va_mf.voteanalysis_npx n ON n.companyid = co.companyid AND n.meetingdate = co.d {only}", .con = con))
  x <- unique(x)
  x$meeting_date <- as.Date(x$meeting_date)
  x$filing <- ifelse(grepl("\\d{10}-\\d{2}-\\d{6}", x$filing), sub(".*?(\\d{10}-\\d{2}-\\d{6}).*", "\\1", x$filing), NA)
  # Older ballots name only the filing. Its filer is the fund's trust.
  x$cik_source <- ifelse(is.na(x$fund_cik) | x$fund_cik == 0, NA, "ISS")
  open <- is.na(x$cik_source) & !is.na(x$filing)
  if (any(open)) {
    f <- .fund_query(con, glue::glue_sql("SELECT DISTINCT accession, cik FROM wrdssec.wrds_forms
      WHERE accession IN ({unique(x$filing[open])*})", .con = con))
    f <- f[!f$accession %in% f$accession[duplicated(f$accession)], ]
    found <- as.numeric(f$cik)[match(x$filing[open], f$accession)]
    x$fund_cik[open] <- found
    x$cik_source[open] <- ifelse(is.na(found), NA, "SEC filing")
  }
  none <- setdiff(label, x$label)
  if (length(none)) message("No fund votes found for: ", paste(none, collapse = ", "), ".")
  attr(x, "source") <- "iss_va_mf.voteanalysis_npx; filers from wrdssec.wrds_forms"
  tibble::as_tibble(x)
}

# Names that differ only in punctuation or in words such as "Fund" are the same.
.fund_name_key <- function(s) {
  s <- tolower(gsub("&", " and ", s, fixed = TRUE))
  s <- sub("\\s+-\\s+(sub.?advis[eo]r.?\\s*)?.*$", "", s, perl = TRUE)
  s <- sub("^\\d[a-z]\\d+\\s+", "", s, perl = TRUE)
  s <- gsub("\\([^)]*\\)", "", s)
  s <- gsub("\\b(fund|portfolio|shares|share|the)\\b", " ", s, perl = TRUE)
  gsub("[^a-z0-9]", "", s)
}

# The CRSP portfolio of each fund on the meeting date: by SEC series number, or by the
# same name inside the same trust. Two possible portfolios means no link.
link_fund_portfolios <- function(votes, con = wrds_start(reference = FALSE)) {
  need <- c("fund_name", "series_id", "fund_cik", "meeting_date")
  .ownership_require_columns(votes, need, "Votes")
  series <- ifelse(is.na(votes$series_id) | !nzchar(votes$series_id), NA, votes$series_id)
  cik <- suppressWarnings(as.numeric(votes$fund_cik))
  day <- as.Date(votes$meeting_date)
  want_s <- unique(series[!is.na(series)]); want_c <- unique(cik[!is.na(cik) & cik > 0])
  votes$crsp_portno <- NA_real_; votes$link <- NA_character_
  if (!length(want_s) && !length(want_c)) return(votes)
  test <- c(if (length(want_c)) glue::glue_sql("comp_cik::bigint IN ({want_c*})", .con = con),
            if (length(want_s)) glue::glue_sql("series_cik IN ({want_s*})", .con = con))
  map <- .fund_query(con, glue::glue_sql("SELECT crsp_fundno, comp_cik, series_cik FROM crsp_q_mutualfunds.crsp_cik_map
    WHERE {DBI::SQL(paste(test, collapse = ' OR '))}", .con = con))
  if (!nrow(map)) return(votes)
  funds <- unique(map$crsp_fundno); early <- min(day); late <- max(day)
  port <- .fund_query(con, glue::glue_sql("SELECT crsp_fundno, crsp_portno, begdt, enddt FROM crsp_q_mutualfunds.crsp_portno_map
    WHERE crsp_fundno IN ({funds*})", .con = con))
  name <- .fund_query(con, glue::glue_sql("SELECT crsp_fundno, fund_name, chgdt, chgenddt FROM crsp_q_mutualfunds.fund_names
    WHERE crsp_fundno IN ({funds*}) AND chgdt <= {late} AND (chgenddt >= {early} OR chgenddt IS NULL)", .con = con))
  live <- function(from, to, d) (is.na(from) | as.Date(from) <= d) & (is.na(to) | as.Date(to) >= d)
  # "Trust: Series; Class A" can match as the whole legal name or the series alone.
  legal <- sub(";.*$", "", name$fund_name)
  name$key <- .fund_name_key(legal)
  name$short <- ifelse(grepl(":", legal), .fund_name_key(sub("^.*:", "", legal)), name$key)
  key <- .fund_name_key(votes$fund_name)
  ask <- paste(series, cik, key, day, sep = "|")
  found <- lapply(split(seq_along(ask), ask), function(i) {
    i <- i[1L]
    f <- map$crsp_fundno[map$series_cik %in% series[i] & !is.na(series[i])]
    how <- "series"
    if (!length(f) && !is.na(cik[i])) {
      mine <- name$crsp_fundno %in% map$crsp_fundno[as.numeric(map$comp_cik) %in% cik[i]]
      n <- name[mine & live(name$chgdt, name$chgenddt, day[i]), ]
      f <- unique(n$crsp_fundno[nzchar(key[i]) & (n$key == key[i] | n$short == key[i])])
      how <- "trust and name"
    }
    p <- unique(port$crsp_portno[port$crsp_fundno %in% f & live(port$begdt, port$enddt, day[i])])
    list(portno = if (length(p) == 1L) p else NA_real_,
         link = if (length(p) == 1L) how else if (length(p)) "more than one portfolio" else NA_character_)
  })
  votes$crsp_portno <- vapply(found, `[[`, 1, "portno")[ask]
  votes$link <- vapply(found, `[[`, "", "link")[ask]
  votes
}

# Shares of one stock in each portfolio on each report date. NA means CRSP has no report
# for that day; 0 means there is a report and the stock is not in it.
fund_positions <- function(portno, permno, date, con = wrds_start(reference = FALSE)) {
  x <- data.frame(crsp_portno = as.numeric(portno), permno = as.integer(permno), report_date = as.Date(date))
  x <- unique(x[stats::complete.cases(x), ])
  if (!nrow(x)) return(tibble::tibble(crsp_portno = numeric(), permno = integer(), report_date = as.Date(character()), shares = numeric()))
  parts <- lapply(split(unique(x$crsp_portno), ceiling(seq_along(unique(x$crsp_portno)) / 25)), function(p) {
    k <- x[x$crsp_portno %in% p, ]
    list(seen = .fund_query(con, glue::glue_sql("SELECT DISTINCT crsp_portno, report_dt FROM crsp_q_mutualfunds.holdings
           WHERE crsp_portno IN ({p*}) AND report_dt IN ({unique(k$report_date)*})", .con = con)),
         held = .fund_query(con, glue::glue_sql("SELECT crsp_portno, report_dt, permno, cusip, security_rank, security_name, eff_dt, nbr_shares
           FROM crsp_q_mutualfunds.holdings WHERE crsp_portno IN ({p*}) AND report_dt IN ({unique(k$report_date)*})
           AND permno IN ({unique(k$permno)*})", .con = con)))
  })
  seen <- do.call(rbind, lapply(parts, `[[`, "seen")); held <- do.call(rbind, lapply(parts, `[[`, "held"))
  held <- held[order(held$eff_dt, decreasing = TRUE), ] # keep the newest copy of a line
  held <- held[!duplicated(held[c("crsp_portno", "report_dt", "permno", "cusip", "security_rank", "security_name")]), ]
  held <- held[!is.na(held$nbr_shares) & held$nbr_shares > 0, ]
  id <- function(p, d) paste(p, as.Date(d))
  total <- tapply(held$nbr_shares, paste(id(held$crsp_portno, held$report_dt), held$permno), sum)
  shares <- as.vector(total[paste(id(x$crsp_portno, x$report_date), x$permno)])
  x$shares <- ifelse(is.na(shares), ifelse(id(x$crsp_portno, x$report_date) %in% id(seen$crsp_portno, seen$report_dt), 0, NA), shares)
  tibble::as_tibble(x)
}
