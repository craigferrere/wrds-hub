# Shareholder meetings from ISS: record dates, meeting dates and vote counts.
#
#   get_meetings("779287", "2016-01-01", "2016-12-31", about = "merger")

# One row per ballot item, for each CUSIP given. `about` keeps items whose text contains a word.
# ISS changes a company's CUSIP from year to year but keeps its company ID, so the ID finds the rest.
get_meetings <- function(ids, start, end = Sys.Date(), about = NULL, con = wrds_start(reference = FALSE)) {
  six <- unique(substr(toupper(trimws(as.character(ids))), 1L, 6L)); six <- six[!is.na(six) & nchar(six) == 6L]
  start <- as.Date(start); end <- as.Date(end)
  if (!length(six)) stop("Give at least one CUSIP.", call. = FALSE)
  if (is.na(start) || is.na(end) || start > end) stop("Use a start date before the end date.", call. = FALSE)
  words <- if (is.null(about)) DBI::SQL("") else {
    each <- glue::glue_sql("(itemdesc ILIKE {paste0('%', about, '%')} OR agendageneraldesc ILIKE {paste0('%', about, '%')})", .con = con)
    DBI::SQL(paste0("AND (", paste(each, collapse = " OR "), ")"))
  }
  x <- .deal_query(con, glue::glue_sql("
    WITH asked AS (SELECT DISTINCT left(cusip, 6) AS cusip6, companyid FROM risk.vavoteresults WHERE left(cusip, 6) IN ({six*}))
    SELECT cusip6, companyid AS company_id, name AS company, meetingid AS meeting_id, meetingtype AS meeting_type, recorddate AS record_date,
           meetingdate AS meeting_date, ballotitemnumber AS item, agendageneraldesc AS topic, itemdesc AS proposal, mgmtrec AS management,
           voterequirement AS needed, base, outstandingshare AS shares_out, votedfor AS votes_for, votedagainst AS votes_against,
           votedabstain AS abstained, brokernonvote AS broker_non_votes, voteresult AS result
    FROM risk.vavoteresults JOIN asked USING (companyid) WHERE meetingdate BETWEEN {start} AND {end} {words}
    ORDER BY meetingdate, meetingid, seqnumber", .con = con))
  for (d in c("record_date", "meeting_date")) x[[d]] <- as.Date(x[[d]])
  # ISS sometimes leaves the record date out or after the meeting.
  bad <- !is.na(x$record_date) & x$record_date > x$meeting_date
  if (any(bad)) { warning(sum(bad), " record dates fall after the meeting; set to missing.", call. = FALSE); x$record_date[bad] <- NA }
  tibble::as_tibble(x)
}
