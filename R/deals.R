# Mergers and acquisitions from LSEG (SDC).
#
#   get_deals("2014-03-14", "2024-12-31", stake = c(25, 100), sought = 100, tender = FALSE)

.deal_query <- function(con, sql) DBI::dbGetQuery(con, sql)

# One row per deal. `stake` is the buyer's percent before the announcement (at least
# the first number, below the second). `sought` is the percent the buyer wants in the end.
# `nation` applies to both sides. `owned` is the percent the buyer held after the deal.
get_deals <- function(start, end = Sys.Date(), stake = NULL, sought = NULL, form = NULL, tender = NULL,
                      public = NULL, ids = NULL, status = NULL, buyer_public = NULL, nation = NULL, owned = NULL,
                      different_parents = FALSE, con = wrds_start(reference = FALSE)) {
  start <- as.Date(start); end <- as.Date(end)
  if (is.na(start) || is.na(end) || start > end) stop("Use a start date before the end date.", call. = FALSE)
  if (!is.null(stake) && (!is.numeric(stake) || length(stake) != 2L || anyNA(stake) || stake[1L] >= stake[2L])) {
    stop("Write stake as two numbers, such as c(25, 100).", call. = FALSE)
  }
  keep <- list(glue::glue_sql("dateann BETWEEN {start} AND {end}", .con = con))
  add <- function(sql) keep[[length(keep) + 1L]] <<- sql
  if (!is.null(stake)) add(glue::glue_sql("phda >= {stake[1]} AND phda < {stake[2]}", .con = con))
  if (!is.null(sought)) add(glue::glue_sql("psoughtown = {sought}", .con = con))
  if (!is.null(form)) add(glue::glue_sql("form IN ({form*})", .con = con))
  if (!is.null(tender)) add(glue::glue_sql("tender = {if (isTRUE(tender)) 'Yes' else 'No'}", .con = con))
  if (!is.null(public)) add(DBI::SQL(if (isTRUE(public)) "tpublic = 'Public'" else "tpublic <> 'Public'"))
  if (!is.null(status)) add(glue::glue_sql("status IN ({status*})", .con = con))
  if (!is.null(buyer_public)) add(DBI::SQL(if (isTRUE(buyer_public)) "apublic = 'Public'" else "apublic <> 'Public'"))
  if (!is.null(nation)) add(glue::glue_sql("tnationcode = {nation} AND anationcode = {nation}", .con = con))
  if (!is.null(owned)) add(glue::glue_sql("pctown = {owned}", .con = con))
  if (isTRUE(different_parents)) add(DBI::SQL("aup <> tup"))
  if (!is.null(ids)) {
    six <- unique(substr(toupper(as.character(ids)), 1L, 6L))
    add(glue::glue_sql("left(master_cusip, 6) IN ({six*})", .con = con))
  }
  where <- DBI::SQL(paste(vapply(keep, as.character, ""), collapse = " AND "))
  out <- .deal_query(con, glue::glue_sql("
    SELECT master_deal_no AS deal_id, dateann AS announced, dateeff AS closed, datewith AS withdrawn,
           tmanames AS target, amanames AS buyer, left(master_cusip, 6) AS target_cusip6, tticker AS target_ticker,
           tnationcode AS target_nation, tpublic AS target_status, form, status, tender, phda AS stake_before,
           pheld AS stake_held, psoughtown AS percent_sought, deal_value,
           pctown AS percent_owned, pct_cash, pct_stk AS pct_stock, pct_other, left(acusip, 6) AS buyer_cusip6,
           tup AS target_parent, aup AS buyer_parent, apublic AS buyer_status, attitude
    FROM tr_sdc_ma.wrds_ma_details WHERE {where} ORDER BY dateann, master_deal_no", .con = con))
  out$deal_id <- as.character(out$deal_id)
  for (d in c("announced", "closed", "withdrawn")) out[[d]] <- as.Date(out[[d]])
  six <- unique(out$target_cusip6[!is.na(out$target_cusip6)])
  company <- if (length(six)) .deal_query(con, glue::glue_sql("
    SELECT left(n.cusip, 6) AS cusip6, n.gvkey, c.incorp FROM comp.names n LEFT JOIN comp.company c USING (gvkey)
    WHERE left(n.cusip, 6) IN ({six*})", .con = con)) else data.frame(cusip6 = character(), gvkey = character(), incorp = character())
  join <- function(x, by) vapply(split(x, by), function(v) {
    v <- sort(unique(v[!is.na(v) & nzchar(v)])); if (length(v)) paste(v, collapse = ";") else NA_character_ }, "")
  at <- match(out$target_cusip6, unique(company$cusip6))
  out$in_compustat <- !is.na(at)
  out$gvkey <- unname(join(company$gvkey, company$cusip6)[out$target_cusip6])
  out$incorporated <- unname(join(company$incorp, company$cusip6)[out$target_cusip6])
  out <- tibble::as_tibble(out)
  attr(out, "source") <- "tr_sdc_ma.wrds_ma_details; state of incorporation is Compustat's current one"
  out
}

# SEC filings of one type, with the company they are about.
find_filings <- function(forms, start, end = Sys.Date(), state = NULL, con = wrds_start(reference = FALSE)) {
  start <- as.Date(start); end <- as.Date(end)
  place <- if (is.null(state)) DBI::SQL("") else glue::glue_sql("AND r.regstate_inc IN ({state*})", .con = con)
  x <- .deal_query(con, glue::glue_sql("
    SELECT DISTINCT r.regcik AS cik, r.regconame AS company, r.regstate_inc AS incorporated, f.form, f.fdate AS filed, f.accession
    FROM wrdssec.wrds_forms f JOIN wrdssec.wrds_forms_reg r ON r.accession = f.accession
    WHERE f.form IN ({forms*}) AND f.fdate BETWEEN {start} AND {end} AND r.regrole = 'SUBJECT COMPANY' {place}
    ORDER BY filed, cik", .con = con))
  x$filed <- as.Date(x$filed)
  x$cik <- sprintf("%010.0f", as.numeric(x$cik))
  tibble::as_tibble(x)
}
