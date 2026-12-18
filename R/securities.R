# Class-level Capital IQ equity observations by GVKEY and fiscal period.
company_securities <- function(gvkey, start_date, end_date = start_date,
                               filed_by = NULL, con = wrds_start(reference = FALSE)) {
  snapshot <- missing(end_date)
  parse_date <- function(value, label) {
    value <- as.Date(value)
    if (length(value) != 1L || is.na(value) || !is.finite(as.numeric(value))) {
      stop(label, " must be one valid date.", call. = FALSE)
    }
    value
  }
  from <- parse_date(start_date, "start_date")
  through <- parse_date(end_date, "end_date")
  if (from > through) stop("start_date must be on or before end_date.", call. = FALSE)
  if (!is.null(filed_by)) filed_by <- parse_date(filed_by, "filed_by")
  gvkey <- trimws(as.character(gvkey))
  if (!length(gvkey) || any(!grepl("^[0-9]{1,6}$", gvkey))) {
    stop("Supply one or more numeric GVKEYs, preferably as character strings.", call. = FALSE)
  }
  keys <- unique(sprintf("%06d", as.integer(gvkey)))
  lower_bound <- if (snapshot) DBI::SQL("") else glue::glue_sql(
    "AND e.periodenddate >= {from}", .con = con)
  filing_bound <- if (is.null(filed_by)) DBI::SQL("") else glue::glue_sql(
    "AND e.filingdate <= {filed_by}", .con = con)
  latest <- DBI::SQL(if (snapshot)
    "WHERE periodenddate = newest"
    else "")

  rows <- .securities_query(con, glue::glue_sql(
    "WITH reports AS (
       SELECT e.gvkey, e.componentid, e.securityid, e.capitalstructuredescription,
              s.capitalstructuresubtypename, e.startdate, e.inactivedate,
              e.periodenddate, e.filingdate, e.votingrightstypeid, e.votingrights,
              CASE WHEN e.dataitemid = 24144 AND e.dataitemvalue >= 0
                THEN e.dataitemvalue * u.unittypevalue END AS shares,
              CASE WHEN e.dataitemid = 24146 AND e.dataitemvalue > 0
                THEN e.dataitemvalue * u.unittypevalue END AS filing_shares
       FROM ciq_capstrct.wrds_equity e
       LEFT JOIN ciq_capstrct.ciqcapsteqsubtype s USING (capitalstructuresubtypeid)
       LEFT JOIN ciq_capstrct.ciqfinunittype u USING (unittypeid)
       WHERE e.gvkey IN ({keys*}) AND e.periodenddate <= {through} {lower_bound} {filing_bound}
         AND e.componentid IS NOT NULL
         AND s.capitalstructuretypeid IS DISTINCT FROM 1
         AND (e.startdate IS NULL OR e.startdate <= e.periodenddate)
         AND (e.inactivedate IS NULL OR e.inactivedate > e.periodenddate)
     ),
     chosen_periods AS (
       SELECT * FROM (SELECT r.*, max(periodenddate) OVER (PARTITION BY gvkey) AS newest FROM reports r) p {latest}
     ),
     first_reports AS (
       SELECT *, dense_rank() OVER (
         PARTITION BY gvkey, componentid, periodenddate
         ORDER BY (shares IS NULL), (filing_shares IS NULL), filingdate NULLS LAST
       ) AS report_rank
       FROM chosen_periods
     )
     SELECT DISTINCT gvkey, componentid::text AS issue_id, securityid::text AS security_id,
            capitalstructuredescription AS equity_class,
            capitalstructuresubtypename AS equity_type,
            startdate AS issue_start, inactivedate AS issue_inactive,
            periodenddate AS period_end, filingdate AS filing_date,
            CASE WHEN votingrightstypeid = 1 THEN 0::double precision
                 WHEN votingrightstypeid = 4 AND votingrights >= 0 THEN votingrights::double precision END
              AS votes_per_share,
            COALESCE(v.votingrightstypename, 'Unavailable') AS voting_status,
            COALESCE(shares, filing_shares)::double precision AS shares_outstanding,
            CASE WHEN shares IS NOT NULL THEN 'period end' WHEN filing_shares IS NOT NULL THEN 'filing date' END AS count_basis
     FROM first_reports f
     LEFT JOIN ciq_capstrct.ciqcapsteqvotingrightstype v USING (votingrightstypeid)
     WHERE report_rank = 1
     ORDER BY gvkey, period_end, issue_id", .con = con))

  rows <- tibble::as_tibble(.securities_counts(con, as.data.frame(rows)))
  coverage <- tibble::tibble(gvkey = keys, status = ifelse(
    keys %in% rows$gvkey, "found equity observations", "no equity observations"))
  attr(rows, "coverage") <- coverage
  attr(rows, "source") <- "Capital IQ Capital Structure (ciq_capstrct.wrds_equity); splits and totals checked with Compustat and CRSP"
  report <- unique(rows[rows$total_check %in% "differs", c("gvkey", "period_end")])
  if (nrow(report)) {
    warning("Share classes do not add up to Compustat's company total in ", nrow(report), " of ",
            nrow(unique(rows[c("gvkey", "period_end")])), " company periods. See total_check.", call. = FALSE)
  }
  if (any(rows$repeats_differ)) {
    warning("Some classes are listed twice with different counts. See repeats_differ.", call. = FALSE)
  }
  rows
}

.securities_query <- function(con, sql) DBI::dbGetQuery(con, sql)

# Capital IQ restates old counts in today's split terms. This puts them back, and drops repeats.
.securities_counts <- function(con, x) {
  x$shares_listed <- x$shares_outstanding
  x$split_factor <- rep(1, nrow(x)); x$company_total <- rep(NA_real_, nrow(x))
  x$total_check <- rep("not checked", nrow(x)); x$repeats_differ <- rep(FALSE, nrow(x))
  if (!nrow(x)) return(x)
  x$period_end <- as.Date(x$period_end)
  facts <- .securities_facts(con, unique(x[c("gvkey", "period_end")]))
  part <- paste(x$gvkey, x$period_end)
  done <- lapply(split(x, part), function(d) .securities_fix(d,
    facts$total[facts$total$gvkey == d$gvkey[1L] & facts$total$period_end == d$period_end[1L], ],
    facts$traded[facts$traded$gvkey == d$gvkey[1L] & facts$traded$period_end == d$period_end[1L], ]))
  out <- do.call(rbind, unname(done))
  out <- out[order(out$gvkey, out$period_end, out$issue_id), ]
  rownames(out) <- NULL
  out
}

# Compustat's company total and split factor, and each traded class in CRSP, at the period's end.
.securities_facts <- function(con, periods) {
  none <- list(
    total = data.frame(gvkey = character(), period_end = as.Date(character()), total = numeric(), factor = numeric()),
    traded = data.frame(gvkey = character(), period_end = as.Date(character()), permno = integer(), factor = numeric(),
      so = numeric(), price = numeric()))
  stock <- DBI::SQL(getOption("wrds.crsp_stock", "crsp_q_stock"))
  links <- DBI::SQL(getOption("wrds.crsp_ccm", "crsp_q_ccm"))
  out <- none
  for (part in split(periods, ceiling(seq_len(nrow(periods)) / 2000))) {
    values <- DBI::SQL(paste(glue::glue_sql("({part$gvkey}::text, {part$period_end}::date)", .con = con), collapse = ", "))
    read <- function(what, sql) tryCatch(.securities_query(con, sql), error = function(e) {
      warning("Could not read ", what, ". Share counts may be in today's split terms: ", conditionMessage(e), call. = FALSE); NULL })
    a <- read("Compustat", glue::glue_sql("
      WITH p(gvkey, period_end) AS (VALUES {values})
      SELECT DISTINCT ON (p.gvkey, p.period_end) p.gvkey, p.period_end, f.cshoq::double precision * 1e6 AS total,
        f.ajexq::double precision AS factor
      FROM p JOIN comp.fundq f ON f.gvkey = p.gvkey AND f.datadate BETWEEN p.period_end - 20 AND p.period_end + 20
        AND f.indfmt = 'INDL' AND f.consol = 'C' AND f.datafmt = 'STD' AND f.popsrc = 'D' AND f.cshoq > 0
      ORDER BY p.gvkey, p.period_end, abs(f.datadate - p.period_end), f.cshoq DESC", .con = con))
    b <- read("CRSP", glue::glue_sql("
      WITH p(gvkey, period_end) AS (VALUES {values})
      SELECT DISTINCT ON (p.gvkey, p.period_end, l.lpermno) p.gvkey, p.period_end, l.lpermno AS permno,
        d.dlycumfacshr::double precision AS factor, d.shrout::double precision * 1000 AS so, abs(d.dlyprc)::double precision AS price
      FROM p JOIN {links}.ccmxpf_lnkhist l ON l.gvkey = p.gvkey AND l.linktype IN ('LC', 'LU')
        AND p.period_end BETWEEN coalesce(l.linkdt, '-infinity'::date) AND coalesce(l.linkenddt, 'infinity'::date)
      JOIN {stock}.dsf_v2 d ON d.permno = l.lpermno AND d.dlycaldt BETWEEN p.period_end - 6 AND p.period_end AND d.shrout > 0
      ORDER BY p.gvkey, p.period_end, l.lpermno, d.dlycaldt DESC", .con = con))
    if (NROW(a)) { a$period_end <- as.Date(a$period_end); out$total <- rbind(out$total, a[names(none$total)]) }
    if (NROW(b)) { b$period_end <- as.Date(b$period_end); out$traded <- rbind(out$traded, b[names(none$traded)]) }
  }
  out
}

# One company and period.
.securities_fix <- function(d, total, traded) {
  size <- if (nrow(total)) total$total[1L] else NA_real_
  usable <- function(f) f[!is.na(f) & f > 0]
  # Compustat's factor is right most often, then CRSP's.
  tries <- unique(c(usable(total$factor), usable(traded$factor), 1))
  if (!any(abs(tries - 1) > 0.001)) tries <- 1

  # The same class listed twice in one filing: usually an exact count and a rounded one.
  zeros <- function(v) { v <- round(v); n <- 0L; while (!is.na(v) && v > 0 && v %% 10 == 0) { v <- v / 10; n <- n + 1L }; n }
  rest <- function(id) sum(d$shares_listed[!duplicated(d$issue_id) & d$issue_id != id], na.rm = TRUE)
  keep <- rep(TRUE, nrow(d))
  for (id in unique(d$issue_id[duplicated(d$issue_id)])) {
    w <- which(d$issue_id == id)
    v <- d$shares_listed[w]
    exact <- vapply(v, zeros, 0L)
    apart <- sum(!is.na(v)) > 1L && max(v, na.rm = TRUE) > 1.01 * min(v, na.rm = TRUE)
    off <- if (apart && !is.na(size)) vapply(v, function(n) min(abs(log(pmax(n + rest(id), 1) / tries / size))), 0) else rep(0, length(w))
    best <- w[order(is.na(v), round(off, 2), exact)][1L]
    d$repeats_differ[best] <- apart
    keep[setdiff(w, best)] <- FALSE
  }
  d <- d[keep, , drop = FALSE]

  listed <- d$shares_listed
  weight <- rep(1, nrow(d)); own <- rep(NA_real_, nrow(d))
  if (nrow(traded) > 1L) {
    # Classes can split separately and differ in value. Match each one to a traded stock by its count.
    base <- traded$price[which.max(traded$so)]
    rate <- traded$price / base
    rate <- ifelse(is.na(rate) | (rate > 2 / 3 & rate < 1.5), 1, signif(rate, 2))
    for (i in seq_len(nrow(d))) {
      miss <- abs(listed[i] / traded$factor / traded$so - 1)
      k <- which.min(miss)
      if (length(k) && miss[k] <= 0.05) { own[i] <- traded$factor[k]; weight[i] <- rate[k] }
    }
  }
  factors <- lapply(tries, function(f) ifelse(is.na(own), f, own))
  sums <- vapply(factors, function(f) sum(listed / f * weight, na.rm = TRUE), 0)
  pick <- 1L; miss <- rep(NA_real_, length(sums))
  if (!is.na(size) && any(sums > 0)) {
    # Compustat may count in any class: Berkshire in A shares until 2010, in B since.
    miss <- vapply(sums, function(n) min(abs(log(pmax(n / unique(c(1, weight)), 1) / size))), 0)
    fits <- which(miss <= 0.03)
    pick <- if (length(fits)) fits[1L] else which.min(miss)
  }
  d$split_factor <- factors[[pick]]
  d$shares_outstanding <- round(listed / d$split_factor)
  # A big reverse split can leave Capital IQ with a count rounded to nothing.
  lost <- !is.na(listed) & listed == 0 & any(tries < 0.5) & !is.na(size)
  d$shares_outstanding[lost] <- NA_real_
  d$company_total <- size
  d$total_check <- if (is.na(size) || all(is.na(d$shares_outstanding))) "not checked" else
    if (miss[pick] %in% NA || miss[pick] > 0.05) "differs" else "matches"
  d
}
