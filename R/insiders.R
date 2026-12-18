# Company insiders: officers, directors and owners of more than 10% (SEC Forms 3, 4 and 5).
#
#   get_insiders("SGEN", "2019-12-31")                        every form in the 5 years before
#   get_insiders("SGEN", "2019-12-31", look_back = 10)        10 years before
#   get_insiders("SGEN", "2019-12-31", look_back = "all")     everything before
#   get_insiders("SGEN", "2019-12-31", start = "2019-01-01")  a date range
#   insider_holdings("SGEN", "2019-12-31")                    what each insider held that day
#
# Data: LSEG (Thomson) insider files, 1986 on. SEC filing records show who filed together.

.insider_query <- function(con, sql) DBI::dbGetQuery(con, sql)

get_insiders <- function(ids, date = Sys.Date(), look_back = 5, start = NULL, forms = c("3", "4", "5"),
                         id_type = "auto", co_reporters = TRUE, con = wrds_start(reference = FALSE)) {
  ask <- .insider_inputs(ids, date, look_back, start, id_type)
  forms <- match.arg(as.character(forms), c("3", "4", "5"), several.ok = TRUE)
  company <- .insider_companies(con, ask)
  found <- company$codes
  rows <- .insider_empty()
  if (nrow(found)) {
    find <- merge(found, ask[c("input_index", "start", "date")], by = "input_index")
    raw <- dplyr::bind_rows(lapply(split(find, ceiling(match(find$input_index, unique(find$input_index)) / 200)),
      function(batch) .insider_query(con, .insider_sql(con, batch, forms))))
    if (nrow(raw)) rows <- .insider_tidy(raw)
  }
  sec_status <- "not requested"
  sec <- NULL
  if (co_reporters && nrow(rows)) {
    sec <- tryCatch(.insider_sec(con, company, ask, rows), error = function(e) {
      message("Could not read SEC filing records, so joint filers are not marked: ", conditionMessage(e))
      NULL
    })
    sec_status <- if (is.null(sec)) "failed" else "used"
    if (!is.null(sec)) rows <- .insider_match(rows, sec)
  }
  rows$input_id <- ask$input_id[rows$input_index]
  rows <- rows[order(rows$input_index, rows$filed, rows$filing_id, rows$kind, rows$line), ]
  rows <- tibble::as_tibble(rows[c("input_index", "input_id", setdiff(names(rows), c("input_index", "input_id")))])
  n <- tabulate(rows$input_index, nrow(ask))
  coverage <- ask
  coverage$company <- company$names[as.character(ask$input_index)]
  coverage$rows <- n
  coverage$status <- ifelse(!ask$valid, "not a usable ID", ifelse(!ask$input_index %in% found$input_index, ifelse(ask$id_type == "ticker", "company not found; use the ticker of that time", "company not found"),
    ifelse(n > 0L, "found", "no forms in this period")))
  coverage$valid <- NULL
  attr(rows, "coverage") <- tibble::as_tibble(coverage)
  attr(rows, "companies") <- company
  attr(rows, "sec_records") <- sec_status
  attr(rows, "sec_filings") <- sec
  attr(rows, "source") <- "LSEG insider filings (tr_insiders); SEC filing records (wrdssec.wrds_forms_reg)"
  missed <- coverage$input_id[coverage$status != "found"]
  if (length(missed)) {
    warning("No insider forms for ", length(missed), " of ", nrow(ask), ": ", paste(utils::head(missed, 5L), collapse = ", "),
      if (length(missed) > 5L) ", ...", ". See attr(result, \"coverage\").", call. = FALSE)
  }
  rows
}

# One row per input: cleaned ID and date range.
.insider_inputs <- function(ids, date, look_back, start, id_type) {
  id_type <- match.arg(id_type, c("auto", "permno", "gvkey", "cusip6", "cusip8", "cusip9", "ticker"))
  if (is.data.frame(ids)) {
    if (!all(c("gvkey", "permno") %in% names(ids))) stop("Use a table from pick_company(), or a list of IDs.", call. = FALSE)
    type <- ifelse(!is.na(ids$permno), "permno", "gvkey")
    ids <- as.character(ifelse(!is.na(ids$permno), ids$permno, ids$gvkey))
  } else {
    if (is.numeric(ids)) ids <- ifelse(is.na(ids), NA, format(ids, scientific = FALSE, trim = TRUE))
    ids <- as.character(ids)
    type <- if (id_type == "auto") .wrds_price_type(ids) else rep(id_type, length(ids))
  }
  n <- length(ids)
  if (!n) stop("Give at least one ID.", call. = FALSE)
  as_date <- function(x, label) {
    if (!length(x) %in% c(1L, n)) stop("Give one ", label, ", or one per ID.", call. = FALSE)
    x <- tryCatch(as.Date(x), error = function(e) stop("The ", label, " must look like \"2024-12-31\".", call. = FALSE))
    if (anyNA(x)) stop("Every ", label, " must be filled in.", call. = FALSE)
    rep(x, length.out = n)
  }
  to <- as_date(date, "date")
  if (!is.null(start)) {
    from <- as_date(start, "start date")
  } else if (identical(tolower(as.character(look_back)), "all")) {
    from <- rep(as.Date("1980-01-01"), n)
  } else {
    if (!is.numeric(look_back) || length(look_back) != 1L || is.na(look_back) || look_back <= 0) {
      stop("look_back is a number of years, such as 5, or \"all\".", call. = FALSE)
    }
    from <- as.Date(lubridate::`%m-%`(to, months(as.integer(round(12 * look_back)))))
  }
  if (any(from > to)) stop("The start date must not be after the date.", call. = FALSE)
  key <- toupper(trimws(ids))
  shape <- c(permno = "^[0-9]{1,9}$", gvkey = "^[0-9]{1,6}$", cusip6 = "^[A-Z0-9*@#]{6}$",
             cusip8 = "^[A-Z0-9*@#]{8}$", cusip9 = "^[A-Z0-9*@#]{9}$", ticker = "^[A-Z0-9]{1,7}([-. /][A-Z])?$")
  valid <- !is.na(key) & !is.na(type) & mapply(function(k, t) t %in% names(shape) && grepl(shape[[t]], k), key, type)
  gvkeys <- which(valid & type == "gvkey")
  key[gvkeys] <- sprintf("%06d", as.integer(key[gvkeys]))
  nine <- which(valid & type == "cusip9")
  key[nine] <- substr(key[nine], 1L, 8L)
  data.frame(input_index = seq_len(n), input_id = ids, id_type = type, key = key, start = from, date = to,
             valid = unname(valid), stringsAsFactors = FALSE)
}

# The company each ID named on its date, and every six-digit CUSIP and SEC number it has used.
.insider_companies <- function(con, ask) {
  ask <- ask[ask$valid, ]
  none <- list(codes = data.frame(input_index = integer(), permco = integer(), cusip6 = character()),
               ciks = data.frame(input_index = integer(), cik = character()), names = character())
  if (!nrow(ask)) return(none)
  stock <- getOption("wrds.crsp_stock", "crsp_q_stock")
  links <- getOption("wrds.crsp_ccm", "crsp_q_ccm")
  kind <- sub("cusip9", "cusip8", ask$id_type)
  values <- paste(glue::glue_sql("({ask$input_index}::integer, {kind}::text, {ask$key}::text, {ask$start}::date, {ask$date}::date)",
                                 .con = con), collapse = ", ")
  match_on <- paste0("
       (i.kind = 'permno' AND n.permno::text = ltrim(i.id, '0'))
    OR (i.kind = 'cusip8' AND n.cusip = i.id)
    OR (i.kind = 'cusip6' AND left(n.cusip, 6) = i.id)
    OR (i.kind = 'ticker' AND (n.ticker = i.id OR (i.id ~ '^[A-Z0-9]+[-. /][A-Z]$'
        AND n.ticker = left(i.id, length(i.id) - 2) AND n.shareclass = right(i.id, 1))))")
  if (any(kind == "gvkey")) match_on <- paste0(match_on, "
    OR (i.kind = 'gvkey' AND EXISTS (SELECT 1 FROM ", links, ".ccmxpf_lnkhist l WHERE l.gvkey = i.id AND l.lpermno = n.permno
        AND l.linktype IN ('LC', 'LU', 'LS') AND (l.linkdt IS NULL OR l.linkdt <= i.e) AND (l.linkenddt IS NULL OR l.linkenddt >= i.s)))")
  # The name record on the date; otherwise the nearest earlier one in the period. A ticker
  # names the company that used it then. Permanent IDs may also be used before listing.
  got <- .insider_query(con, DBI::SQL(paste0("
    WITH input(idx, kind, id, s, e) AS (VALUES ", values, "),
    hit AS (SELECT DISTINCT ON (i.idx) i.idx, n.permco, n.issuernm FROM input i JOIN ", stock, ".stocknames_v2 n ON (", match_on, ")
      WHERE (n.namedt <= i.e AND n.nameenddt >= i.s) OR i.kind <> 'ticker'
      ORDER BY i.idx, (n.namedt <= i.e AND n.nameenddt >= i.s) DESC, abs(least(n.nameenddt, i.e) - i.e), n.permno)
    SELECT DISTINCT h.idx AS input_index, h.permco, h.issuernm AS company, left(n.cusip, 6) AS cusip6
    FROM hit h JOIN ", stock, ".stocknames_v2 n USING (permco) WHERE length(n.cusip) = 8")))
  # A CUSIP not in CRSP is still searched for.
  left_over <- ask[!ask$input_index %in% got$input_index & kind %in% c("cusip6", "cusip8"), ]
  codes <- rbind(got[c("input_index", "permco", "cusip6")],
    if (nrow(left_over)) data.frame(input_index = left_over$input_index, permco = NA_integer_, cusip6 = substr(left_over$key, 1L, 6L)))
  if (!nrow(codes)) return(none)
  who <- got[!duplicated(got$input_index), ]
  names_ <- stats::setNames(who$company, who$input_index)
  # 1 marks a link WRDS found doubtful; 0 is too new to be reviewed. A filing must also match by day and name.
  ciks <- tryCatch(.insider_query(con, glue::glue_sql("
    SELECT DISTINCT left(cusip, 6) AS cusip6, cik FROM wrdssec_common.wciklink_cusip
    WHERE left(cusip, 6) IN ({unique(codes$cusip6)*}) AND validated <> 1", .con = con)), error = function(e) NULL)
  if (nrow(got)) {
    comp <- tryCatch(.insider_query(con, DBI::SQL(paste0("
      SELECT DISTINCT n.permco, c.cik FROM ", stock, ".stocknames_v2 n JOIN ", links, ".ccmxpf_lnkhist l ON l.lpermno = n.permno
        AND l.linktype IN ('LC', 'LU', 'LS') JOIN comp.company c ON c.gvkey = l.gvkey
      WHERE c.cik IS NOT NULL AND n.permco IN (", paste(unique(got$permco), collapse = ", "), ")"))), error = function(e) NULL)
  } else comp <- NULL
  links_ <- rbind(
    if (NROW(ciks)) unique(merge(codes, ciks, by = "cusip6")[c("input_index", "cik")]),
    if (NROW(comp)) unique(merge(codes, comp, by = "permco")[c("input_index", "cik")]))
  links_ <- if (is.null(links_)) none$ciks else unique(links_)
  list(codes = unique(codes), ciks = links_, names = names_,
       sure = if (NROW(comp)) unique(merge(codes, comp, by = "permco")[c("input_index", "cik")]))
}

.insider_empty <- function() {
  data.frame(input_index = integer(), permco = integer(), company = character(), form = character(), filed = as.Date(character()),
    trade_date = as.Date(character()), insider = character(), insider_id = character(), role = character(), role_code = character(),
    kind = character(), security = character(), underlying = character(), transaction = character(), code = character(),
    acquired_disposed = character(), shares = numeric(), price = numeric(), shares_held = numeric(), held = character(),
    amended = logical(), units = numeric(), quality_code = character(), filing_id = character(), line = integer(),
    accession = character(), owner_cik = character(), filers = integer(), filed_with = character(), stringsAsFactors = FALSE)
}

.insider_sql <- function(con, batch, forms) {
  values <- DBI::SQL(paste(glue::glue_sql(
    "({batch$input_index}::integer, {batch$permco}::integer, {batch$cusip6}::text, {batch$start}::date, {batch$date}::date)",
    .con = con), collapse = ", "))
  # Old records without an SEC date use the signing or trade date.
  when <- DBI::SQL("coalesce(t.secdate, t.sigdate, t.trandate)")
  head_when <- DBI::SQL("coalesce(t.secdate, t.sigdate)")
  same <- DBI::SQL("i.input_index, i.permco, t.cname AS company, t.formtype AS form, t.secdate AS filed")
  who <- DBI::SQL("t.owner AS insider, t.personid::text AS insider_id, t.rolecode1 AS role_code")
  blank <- DBI::SQL("NULL::date")
  glue::glue_sql("
    WITH i(input_index, permco, cusip6, s, e) AS (VALUES {values})
    SELECT {same}, t.trandate AS trade_date, {who}, 'stock' AS kind, t.sectitle AS security, NULL::text AS underlying,
      t.trancode AS code, t.acqdisp AS ad, t.shares::double precision AS shares, t.tprice::double precision AS price,
      t.sharesheld::double precision AS shares_held, t.ownership AS held, t.amend, NULL::double precision AS units, t.cleanse AS quality_code, t.dcn AS filing_id, t.seqnum::integer AS line
    FROM i JOIN tr_insiders.table1 t USING (cusip6) WHERE {when} BETWEEN i.s AND i.e AND (t.formtype IN ({forms*}) OR t.formtype IS NULL)
    UNION ALL
    SELECT {same}, t.trandate, {who}, 'derivative', t.derivative, t.security, t.trancode, t.acqdisp, t.shares::double precision,
      t.xprice::double precision, t.derivheld::double precision, t.ownership, t.amend, t.num_deriv::double precision, t.cleanse, t.dcn, t.seqnum::integer
    FROM i JOIN tr_insiders.table2 t USING (cusip6) WHERE {when} BETWEEN i.s AND i.e AND (t.formtype IN ({forms*}) OR t.formtype IS NULL)
    UNION ALL
    SELECT {same}, {blank}, {who}, 'blank', NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL, t.dcn, 0
    FROM i JOIN tr_insiders.header t USING (cusip6) WHERE {head_when} BETWEEN i.s AND i.e AND t.formtype IN ({forms*})
      AND NOT EXISTS (SELECT 1 FROM tr_insiders.table1 a WHERE a.dcn = t.dcn)
      AND NOT EXISTS (SELECT 1 FROM tr_insiders.table2 b WHERE b.dcn = t.dcn)", .con = con)
}

# SEC codes for Forms 3, 4 and 5, and two of LSEG's own (3 and 8).
.insider_codes <- c(P = "bought", S = "sold", A = "grant or award", D = "returned to company", F = "shares used to pay price or tax",
  M = "exercised or converted", G = "gift", C = "converted", X = "exercised", J = "other", I = "plan trade", W = "will or inheritance",
  Z = "voting trust", U = "tendered in a deal", K = "equity swap", L = "small acquisition", E = "short position expired",
  H = "long position expired", O = "exercised out of the money", `3` = "Form 3 holding", `8` = "holding only, no trade")
# Only LSEG's common roles. Others keep their code.
.insider_roles <- c(CEO = "chief executive", CFO = "chief financial officer", CB = "chair of the board", D = "director", O = "officer",
  B = "owner of more than 10%", DO = "director and 10% owner", OD = "officer and director", H = "officer, director and 10% owner",
  GC = "general counsel", P = "president", EVP = "executive vice president", SVP = "senior vice president", VP = "vice president")

.insider_tidy <- function(x) {
  empty <- .insider_empty()
  for (column in c("filed", "trade_date")) x[[column]] <- as.Date(x[[column]])
  x <- x[!duplicated(x[c("input_index", "filing_id", "kind", "line")]), ]
  x$role <- unname(.insider_roles[x$role_code])
  x$transaction <- unname(.insider_codes[x$code])
  x$acquired_disposed <- unname(c(A = "acquired", D = "disposed")[x$ad])
  x$held <- unname(c(D = "direct", I = "indirect")[x$held])
  x$amended <- x$amend %in% "A"
  x$accession <- NA_character_; x$owner_cik <- NA_character_; x$filers <- NA_integer_; x$filed_with <- NA_character_
  x[names(empty)]
}

# Forms 3, 4 and 5 on EDGAR for these companies, one row per filing and reporting owner.
.insider_sec <- function(con, company, ask, rows) {
  ciks <- company$ciks[company$ciks$input_index %in% rows$input_index, ]
  if (!nrow(ciks)) return(NULL)
  from <- max(as.Date("1996-01-01"), min(ask$start[ask$input_index %in% ciks$input_index])) - 5L
  to <- max(ask$date[ask$input_index %in% ciks$input_index]) + 5L
  sec <- dplyr::bind_rows(lapply(split(unique(ciks$cik), ceiling(seq_along(unique(ciks$cik)) / 100)), function(batch) {
    .insider_query(con, glue::glue_sql("
      SELECT DISTINCT f.cik, f.accession, left(f.form, 1) AS form, f.fdate AS filed, r.regcik AS owner_cik, r.regconame AS owner,
        (r.regstate_inc IS NOT NULL OR r.regirs IS NOT NULL) AS entity
      FROM wrdssec.wrds_forms f JOIN wrdssec.wrds_forms_reg r ON r.accession = f.accession
      WHERE f.cik IN ({batch*}) AND f.form IN ('3', '4', '5', '3/A', '4/A', '5/A') AND f.fdate BETWEEN {from} AND {to}
        AND r.regrole = 'REPORTING OWNER' AND r.regcik <> f.cik", .con = con))
  }))
  if (!nrow(sec)) return(NULL)
  sec$filed <- as.Date(sec$filed)
  sec$accession <- trimws(sec$accession)
  merge(ciks, sec, by = "cik")
}

.insider_words <- function(x) {
  x <- gsub("[^A-Z0-9 ]", " ", gsub("[.']", "", toupper(x)))
  x <- gsub("\\b(L P|LP|L L C|LLC|INC|CORP|CO|LTD|JR|SR|II|III|IV|MR|DR)\\b", " ", x)
  lapply(strsplit(trimws(gsub(" +", " ", x)), " "), function(w) unique(w[nchar(w) > 1L]))
}

# Attach the SEC filing to each LSEG filing: same company, same day (up to 3 days apart), same name.
.insider_match <- function(rows, sec) {
  key <- unique(rows[!is.na(rows$filed), c("input_index", "filing_id", "insider", "insider_id", "form", "filed")])
  if (!nrow(key)) return(rows)
  key$k <- seq_len(nrow(key))
  sec <- sec[sec$filed >= min(key$filed) - 3L, ]
  days <- do.call(rbind, lapply(-3:3, function(d) data.frame(input_index = sec$input_index, accession = sec$accession,
    sec_form = sec$form, owner_cik = sec$owner_cik, owner = sec$owner, filed = sec$filed - d, off = rep(abs(d), nrow(sec)))))
  m <- merge(key, days, by = c("input_index", "filed"))
  if (nrow(m)) {
    all_names <- unique(c(m$insider, m$owner))
    words <- .insider_words(all_names)
    a <- words[match(m$insider, all_names)]; b <- words[match(m$owner, all_names)]
    both <- mapply(function(x, y) length(intersect(x, y)), a, b)
    small <- pmin(lengths(a), lengths(b)); total <- lengths(a) + lengths(b) - both
    inside <- ifelse(small > 0, both / small, 0)
    m$score <- inside * 0.5 + ifelse(total > 0, both / total, 0) + 0.3 * (m$form == m$sec_form) - 0.05 * m$off
    m <- m[inside >= 0.5, ]
    m <- m[order(m$k, -m$score, m$accession), ]
    m <- m[!duplicated(m$k), ]
  }
  key$accession <- m$accession[match(key$k, m$k)]
  key$owner_cik <- m$owner_cik[match(key$k, m$k)]
  # One SEC number per insider: the most common match.
  seen <- key[!is.na(key$owner_cik), ]
  if (nrow(seen)) {
    count <- stats::aggregate(list(n = seen$k), seen[c("input_index", "insider_id", "owner_cik")], length)
    count <- count[order(-count$n), ]
    count <- count[!duplicated(count[c("input_index", "insider_id")]), ]
    key$owner_cik <- count$owner_cik[match(paste(key$input_index, key$insider_id), paste(count$input_index, count$insider_id))]
  }
  people <- unique(sec[c("input_index", "accession", "owner_cik", "owner")])
  people <- people[!duplicated(people[c("input_index", "accession", "owner_cik")]), ]
  filing <- paste(people$input_index, people$accession)
  n <- table(filing)
  key_filing <- paste(key$input_index, key$accession)
  key$filers <- ifelse(is.na(key$accession), NA_integer_, as.integer(n[key_filing]))
  joint <- which(key$filers > 1L)
  by_filing <- split(seq_len(nrow(people)), filing)
  key$filed_with <- NA_character_
  key$filed_with[joint] <- vapply(joint, function(j) {
    p <- people[by_filing[[key_filing[j]]], ]
    paste(sort(p$owner[p$owner_cik != key$owner_cik[j]]), collapse = "; ")
  }, "")
  at <- match(paste(rows$input_index, rows$filing_id, rows$insider_id), paste(key$input_index, key$filing_id, key$insider_id))
  for (column in c("accession", "owner_cik", "filers", "filed_with")) rows[[column]] <- key[[column]][at]
  rows
}

# What each insider held on a date, from the latest forms filed by then.
# Each block of shares is counted once. See guides/insiders.md.
insider_holdings <- function(ids, date = Sys.Date(), look_back = 5, start = NULL, id_type = "auto", proxy_check = TRUE,
                             con = wrds_start(reference = FALSE)) {
  forms <- get_insiders(ids, date, look_back, start, id_type = id_type, con = con)
  ask <- attr(forms, "coverage")
  company <- attr(forms, "companies")
  x <- as.data.frame(forms)
  x <- x[x$kind %in% c("stock", "derivative") & !is.na(x$shares_held), ]
  # Options and awards are left out. Classes that convert into this one, such as Meta's Class B, stay.
  x <- x[x$kind == "stock" | .insider_convertible(x), ]
  x$as_of <- ask$date[x$input_index]
  # The trade date is when the holding was true. An amended form filed late can describe an old one.
  good <- !is.na(x$trade_date) & !is.na(x$filed) & x$trade_date <= x$filed
  x$held_on <- as.Date(ifelse(good | is.na(x$filed), x$trade_date, x$filed), origin = "1970-01-01")
  x <- x[!is.na(x$held_on) & x$held_on <= x$as_of, ]
  x$person <- ifelse(is.na(x$owner_cik), paste0("LSEG ", x$insider_id), x$owner_cik)
  x$held[is.na(x$held)] <- "not stated"
  x <- x[order(x$input_index, x$held_on, x$filed, x$filing_id, x$line), ]
  x <- .insider_shares(con, x, company)
  traded <- attr(x, "traded")
  latest <- .insider_latest(x)
  x <- .insider_groups(latest, attr(forms, "sec_filings"))
  x <- .insider_unlisted(con, .insider_company_shares(con, x, traded), company)
  x <- .insider_count_once(x)
  x$years_old <- round(as.numeric(x$as_of - x$held_on) / 365.25, 1)
  # Share of the whole company, every class counted; then share of that one class.
  x$percent <- 100 * x$economic_shares / x$company_shares
  x$untraded_shares <- x$untraded
  x$percent_of_class <- 100 * x$shares / x$shares_outstanding
  x <- x[order(x$input_index, -x$counted, -x$shares), ]
  out <- tibble::as_tibble(x[c("input_index", "input_id", "as_of", "company", "insider", "role", "role_code", "kind", "security", "held",
    "shares", "percent", "percent_of_class", "counted", "why_not", "review", "held_on", "filed", "years_old", "economic_shares",
    "company_shares", "untraded_shares", "company_shares_note", "shares_reported", "split_factor", "conversion_rate", "shares_outstanding", "outstanding_note", "group", "filed_with", "insider_id", "owner_cik", "accession", "filing_id")])
  out <- .insider_totals(out)
  totals <- attr(out, "totals")
  attr(out, "coverage") <- ask
  attr(out, "source") <- paste0(attr(forms, "source"), "; CRSP shares outstanding and splits")
  if (nrow(out) && identical(attr(forms, "sec_records"), "failed")) {
    warning("Joint filers could not be checked, so some blocks may be counted twice.", call. = FALSE)
  }
  too_much <- if (nrow(totals)) totals[totals$percent %in% totals$percent[which(totals$percent > 100)], ]
  if (NROW(too_much)) {
    warning("Insiders add up to more than 100% of shares outstanding for ", paste(unique(too_much$input_id), collapse = ", "),
      ". Look for old forms (years_old) or owners who filed separately.", call. = FALSE)
  }
  calls <- .insider_judgment(out)
  attr(out, "judgment_calls") <- calls
  if (nrow(calls)) {
    warning("A fund's block was kept although a joint filer later reported under a tenth of it, for ",
      paste(utils::head(unique(calls$company), 5L), collapse = ", "), if (length(unique(calls$company)) > 5L) ", ...",
      ". See attr(result, \"judgment_calls\").", call. = FALSE)
  }
  missing <- .insider_uncounted(out)
  attr(out, "uncounted_classes") <- missing
  if (nrow(missing)) {
    warning("Insiders hold shares that are not in the company's share count: ",
      paste(utils::head(paste(missing$company, missing$security), 5L), collapse = ", "), if (nrow(missing) > 5L) ", ...",
      ". They may convert into shares. See attr(result, \"uncounted_classes\").", call. = FALSE)
  }
  dated <- unique(out$input_id[grepl("last known", out$company_shares_note)])
  if (length(dated)) warning("Used an old share count for ", paste(utils::head(dated, 5L), collapse = ", "),
    ". See company_shares_note.", call. = FALSE)
  attr(out, "zero") <- attr(latest, "zero")
  proxy <- if (proxy_check) .insider_proxy(con, out, company, forms)
  attr(out, "proxy_check") <- proxy
  off <- if (NROW(proxy)) proxy[proxy$forms_look_low, ]
  if (NROW(off)) {
    warning("Forms show far fewer shares than the proxy statement for ", paste(utils::head(off$executive, 5L), collapse = ", "),
      if (nrow(off) > 5L) ", ...", ". A trust or an old form may be missing. See attr(result, \"proxy_check\") or use fill_insider_gaps().", call. = FALSE)
  }
  closed <- unique(out$input_id[out$outstanding_note %in% "not trading on this date"])
  if (length(closed)) {
    warning("Not trading on the date asked for: ", paste(utils::head(closed, 5L), collapse = ", "),
      if (length(closed) > 5L) ", ...", ". The forms may describe shares that no longer exist.", call. = FALSE)
  }
  early <- nrow(out) && any(out$filed < as.Date("2003-07-01"), na.rm = TRUE)
  if (early) warning("Forms filed before mid-2003 were mostly on paper. Joint filers there cannot be checked.", call. = FALSE)
  out
}

# Classes left out of the share count, such as the Class V of a company whose founders hold units that
# convert into Class A. The percent adds insiders' shares to both sides; other holders' are unknown.
.insider_uncounted <- function(out) {
  k <- out[out$kind %in% "stock" & !out$counted & !is.na(out$company_shares) & out$outstanding_note %in% "this class is not traded" &
    grepl("^(COM|ORD|SH) [B-Z]$", out$security) & # a leftover Class A is the traded class
    grepl("not part of the company's share count|votes only|more than all shares outstanding", out$why_not), ]
  if (!nrow(k)) return(tibble::tibble(input_index = integer(), company = character()))
  d <- dplyr::bind_rows(lapply(split(k, paste(k$input_index, k$security)), function(d) {
    d <- d[!duplicated(paste(d$insider_id, d$held)) & !duplicated(d$shares), ]
    counted <- sum(out$economic_shares[out$input_index == d$input_index[1L] & out$counted], na.rm = TRUE)
    tibble::tibble(input_index = d$input_index[1L], input_id = d$input_id[1L], as_of = d$as_of[1L], company = d$company[1L],
      security = d$security[1L], holders = paste(unique(d$insider), collapse = "; "), uncounted_shares = sum(d$shares),
      percent_as_counted = 100 * counted / d$company_shares[1L],
      percent_if_they_convert = 100 * (counted + sum(d$shares)) / (d$company_shares[1L] + sum(d$shares)))
  }))
  d[d$uncounted_shares >= 0.05 * k$company_shares[match(d$input_index, k$input_index)], ]
}

# Where the one-tenth rule decided: the company's percent as counted, and without the fund's block.
.insider_judgment <- function(out) {
  k <- out[out$counted & grepl("the fund may have sold", out$review), ]
  if (!nrow(k)) return(tibble::tibble(input_index = integer(), company = character()))
  dplyr::bind_rows(lapply(split(k, paste(k$input_index, k$insider_id)), function(d) {
    all <- sum(out$percent[out$input_index == d$input_index[1L] & out$counted], na.rm = TRUE)
    block <- sum(d$percent)
    tibble::tibble(input_index = d$input_index[1L], input_id = d$input_id[1L], as_of = d$as_of[1L], company = d$company[1L],
      fund = d$insider[1L], fund_percent = block, fund_held_on = max(d$held_on), later_filer = sub(" filed later with.*", "", d$review[1L]),
      total_as_counted = all, total_without_block = all - block)
  }))
}

# Percent of each company, and of each class, from the counted rows.
.insider_totals <- function(out) {
  k <- out[out$counted, ]
  add_up <- function(by, size, amount) {
    if (!nrow(k)) return(tibble::tibble())
    k$amount <- k[[amount]]; k$size <- k[[size]]
    t <- dplyr::summarise(dplyr::group_by(k, dplyr::across(dplyr::all_of(by))), insiders = dplyr::n_distinct(insider_id),
      old = sum(amount[years_old > 2]), shares = sum(amount), outstanding = dplyr::first(size), .groups = "drop")
    t$percent <- 100 * t$shares / t$outstanding
    t$percent_over_2_years_old <- 100 * t$old / t$outstanding
    t$old <- NULL
    t
  }
  attr(out, "totals") <- add_up(c("input_index", "input_id", "as_of"), "company_shares", "economic_shares")
  attr(out, "class_totals") <- add_up(c("input_index", "input_id", "as_of", "security"), "shares_outstanding", "shares")
  out
}

# People who ever signed the same form at this company are one group.
.insider_groups <- function(x, sec) {
  x$group <- rep(NA_character_, nrow(x))
  x$entity <- grepl("\\b(LP|L P|LLC|L L C|LTD|INC|CORP|FUND|TRUST|CAPITAL|PARTNERS|PARTNERSHIP|HOLDINGS|MANAGEMENT|ADVISORS|ADVISERS|INVESTMENTS|VENTURES|GROUP|ASSOCIATES|FOUNDATION|PLC|GMBH|CO)\\b",
                    gsub("[.,]", "", toupper(x$insider)))
  if (is.null(sec) || !nrow(sec) || !nrow(x)) return(x)
  # Some people's SEC records list a state, as a company's would. An officer or director is a person.
  people <- unique(x$person[x$role_code %in% setdiff(names(.insider_roles), c("B", "DO"))])
  x$entity <- x$entity | (x$owner_cik %in% sec$owner_cik[sec$entity %in% TRUE] & !x$person %in% people)
  end <- x$as_of[match(sec$input_index, x$input_index)]
  sec <- sec[!is.na(end) & sec$filed <= end, ]
  for (i in unique(x$input_index)) {
    s <- unique(sec[sec$input_index == i, c("accession", "owner_cik")])
    s <- s[s$accession %in% s$accession[duplicated(s$accession)], ]
    if (!nrow(s)) next
    id <- seq_along(unique(s$owner_cik)); names(id) <- unique(s$owner_cik)
    repeat {
      low <- tapply(id[s$owner_cik], s$accession, min)
      new <- tapply(low[s$accession], s$owner_cik, min)
      if (all(new[names(id)] == id)) break
      id[names(new)] <- new
    }
    w <- which(x$input_index == i & x$owner_cik %in% names(id))
    x$group[w] <- paste0(i, "-", id[x$owner_cik[w]])
  }
  x
}

# A class letter from LSEG's title, such as "COM B"; "" for plain common stock; NA for anything else.
.insider_class <- function(title) {
  title <- toupper(trimws(title))
  ifelse(title %in% c("COM", "ORD", "SH", "SBI"), "", ifelse(grepl("^(COM|ORD|SH) [A-Z]$", title), sub("^.* ", "", title), NA_character_))
}

# Put each holding in the as-of date's split terms and find that class's shares outstanding.
.insider_shares <- function(con, x, company) {
  x$shares_reported <- x$shares_held
  x$traded_into <- x$shares # the form's own number of underlying shares
  x$split_factor <- rep(1, nrow(x)); x$shares_outstanding <- rep(NA_real_, nrow(x)); x$outstanding_note <- rep(NA_character_, nrow(x))
  permcos <- unique(stats::na.omit(x$permco))
  if (!length(permcos)) {
    x$shares <- x$shares_reported
    x$class <- .insider_class(ifelse(x$kind == "stock", x$security, x$underlying))
    if (nrow(x)) x$outstanding_note <- "not in CRSP"
    return(x)
  }
  stock <- DBI::SQL(getOption("wrds.crsp_stock", "crsp_q_stock"))
  from <- min(x$held_on); to <- max(x$as_of)
  # CRSP's status X rows are placeholders while a stock trades elsewhere: no price, an old share count, no splits.
  # Days when the split factor changed, or when trading resumed after a gap (prev is the last day before it).
  f <- .insider_query(con, glue::glue_sql("
    SELECT permco, permno, d, f, CASE WHEN d - prev > 60 THEN prev END AS prev FROM (
      SELECT m.permco, m.permno, m.dlycaldt AS d, m.dlycumfacshr::double precision AS f,
        lag(m.dlycumfacshr) OVER (PARTITION BY m.permno ORDER BY m.dlycaldt) AS before,
        lag(m.dlycaldt) OVER (PARTITION BY m.permno ORDER BY m.dlycaldt) AS prev
      FROM {stock}.dsf_v2 m WHERE m.permno IN (SELECT DISTINCT permno FROM {stock}.stocknames_v2 WHERE permco IN ({permcos*}))
        AND m.dlycaldt BETWEEN {from} AND {to} AND m.dlycumfacshr > 0 AND m.tradingstatusflg <> 'X') z
    WHERE before IS DISTINCT FROM f OR d - prev > 60 ORDER BY permno, d", .con = con))
  f$d <- as.Date(f$d)
  f$prev <- if (is.null(f$prev)) rep(as.Date(NA), nrow(f)) else as.Date(f$prev)
  now <- dplyr::bind_rows(lapply(unique(x$as_of), function(day) {
    day <- as.Date(day, origin = "1970-01-01")
    o <- .insider_query(con, glue::glue_sql("
      SELECT DISTINCT ON (m.permno) m.permco, m.permno, m.dlycaldt AS d, m.shrout::double precision * 1000 AS so,
        m.dlycumfacshr::double precision AS f, coalesce(n.shareclass, '') AS class, abs(m.dlyprc)::double precision AS price
      FROM {stock}.dsf_v2 m JOIN {stock}.stocknames_v2 n ON n.permno = m.permno AND m.dlycaldt BETWEEN n.namedt AND n.nameenddt
      WHERE m.permno IN (SELECT DISTINCT permno FROM {stock}.stocknames_v2 WHERE permco IN ({permcos*}))
        AND m.dlycaldt BETWEEN {day}::date - 10 AND {day}::date AND m.sharetype IN ('NS', 'AD', 'SB', 'UG') AND m.securitytype = 'EQTY'
        AND m.shrout > 0 AND m.tradingstatusflg <> 'X' ORDER BY m.permno, m.dlycaldt DESC", .con = con))
    if (nrow(o)) cbind(o, as_of = day)
  }))
  x$class <- .insider_class(ifelse(x$kind == "stock", x$security, x$underlying))
  start <- if (nrow(f)) tapply(f$d, f$permno, min)
  early <- if (length(start) && (any(as.Date(start, origin = "1970-01-01") - from > 60) || any(!is.na(f$prev)))) .insider_early_factors(con, as.integer(names(start)))
  # Same company, date, class and report date: same answer.
  id <- paste(x$permco, x$as_of, x$class, x$held_on)
  first <- which(!duplicated(id))
  ans <- lapply(first, function(j) {
    o <- if (NROW(now)) now[now$permco %in% x$permco[j] & now$as_of == x$as_of[j], ] else NULL
    if (!NROW(o)) return(list(1, NA_real_, "not trading on this date", x$class[j]))
    cl <- x$class[j]
    # Plain "common stock" means the one traded class.
    if (cl %in% "" && nrow(o) == 1L) cl <- o$class
    hit <- if (is.na(cl)) o[0, ] else o[o$class == cl, ]
    # Splits move all classes together, so any class gives the factor.
    p <- if (nrow(hit)) hit[1L, ] else o[1L, ]
    h <- f[f$permno == p$permno, ]
    factor <- if (nrow(h)) h$f[max(1L, sum(h$d <= x$held_on[j]))] / p$f else 1
    # CRSP cannot show splits before its first day or in a gap of two months or more.
    if (nrow(h)) {
      h$prev[1L] <- if (h$d[1L] - x$held_on[j] > 60) x$held_on[j] else NA
      for (m in which(!is.na(h$prev) & h$d > x$held_on[j])) {
        factor <- factor * .insider_early_split(early, p$permno, max(h$prev[m], x$held_on[j]), h$d[m])
      }
    }
    list(factor, if (nrow(hit) == 1L) hit$so else NA_real_,
         if (nrow(hit) == 1L) NA_character_ else if (nrow(hit) > 1L) "more than one traded class fits" else "this class is not traded", cl)
  })
  at <- match(id, id[first])
  x$split_factor <- vapply(ans, function(v) as.numeric(v[[1L]]), 1)[at]
  x$shares_outstanding <- vapply(ans, function(v) as.numeric(v[[2L]]), 1)[at]
  x$outstanding_note <- vapply(ans, function(v) as.character(v[[3L]]), "")[at]
  x$class <- vapply(ans, function(v) as.character(v[[4L]]), "")[at]
  other <- x$kind == "derivative"
  x$shares_outstanding[other] <- NA
  x$outstanding_note[other] <- "a different class"
  x$shares <- x$shares_reported * x$split_factor
  attr(x, "traded") <- now
  x
}

# Compustat's split factors, for times a company was not in CRSP (traded over the counter, for example).
.insider_early_factors <- function(con, permnos) {
  links <- DBI::SQL(getOption("wrds.crsp_ccm", "crsp_q_ccm"))
  k <- tryCatch(.insider_query(con, glue::glue_sql("
    SELECT DISTINCT l.lpermno AS permno, f.datadate, f.ajexq::double precision AS factor
    FROM {links}.ccmxpf_lnkhist l JOIN comp.fundq f ON f.gvkey = l.gvkey AND f.indfmt = 'INDL' AND f.consol = 'C' AND f.datafmt = 'STD' AND f.popsrc = 'D'
    WHERE l.lpermno IN ({permnos*}) AND l.linktype IN ('LC', 'LU', 'LS') AND f.ajexq > 0 ORDER BY 1, 2", .con = con)),
    error = function(e) { message("Could not read Compustat split factors: ", conditionMessage(e)); NULL })
  if (NROW(k)) k$datadate <- as.Date(k$datadate)
  k
}

# Splits between two dates CRSP does not cover: Compustat's factor at the first quarter-end after each.
.insider_early_split <- function(k, permno, held_on, listed) {
  k <- if (NROW(k)) k[k$permno == permno, ] else NULL
  a <- which(k$datadate >= held_on)[1L]; b <- which(k$datadate >= listed)[1L]
  # A quarter far from the report says nothing about it.
  if (!NROW(k) || is.na(a) || is.na(b) || k$datadate[a] - held_on > 120 || k$datadate[b] - listed > 120) return(1)
  k$factor[a] / k$factor[b]
}

# Newest line of each kind. A convertible line covers one account, such as one trust, so accounts
# are followed separately: each new line continues the account whose last balance fits it.
.insider_latest <- function(x) {
  conv <- x$kind == "derivative"
  plain <- x[!conv, ]
  # "COM" and "COM A" can be the same class.
  name <- ifelse(is.na(plain$class), plain$security, ifelse(plain$class == "", "common", plain$class))
  # One form can list several holdings with no trade, one of them the total. Keep the largest of those.
  key <- paste(plain$input_index, plain$person, name, plain$held)
  listed <- plain$code %in% c("3", "8")
  form <- paste(key, plain$filing_id, plain$held_on)
  most <- stats::ave(ifelse(listed, plain$shares_held, -Inf), form, FUN = max)
  all_listed <- stats::ave(as.numeric(listed), form, FUN = min) == 1
  keep <- !all_listed | plain$shares_held == most
  plain <- plain[keep, ]
  plain <- plain[!duplicated(key[keep], fromLast = TRUE), ]
  x$conversion_rate <- NULL
  d <- x[conv, ]
  if (nrow(d)) {
    rate <- ifelse(!is.na(d$units) & !is.na(d$traded_into) & d$units > 0 & d$traded_into > 0, d$traded_into / d$units, NA)
    usual <- tapply(rate, d$input_index, stats::median, na.rm = TRUE)
    d$conversion_rate <- unname(usual[as.character(d$input_index)])
    d$conversion_rate[!is.finite(d$conversion_rate)] <- 1
    d$security <- paste("converts into", d$underlying)
    keep <- unlist(lapply(split(seq_len(nrow(d)), paste(d$input_index, d$person, d$held)), function(g) {
      value <- numeric(); at <- integer()
      for (j in g) {
        # In today's split terms, so a split does not look like a new account.
        h <- d$shares[j]
        n <- if (is.na(d$units[j]) || is.na(d$acquired_disposed[j])) 0 else d$units[j] * d$split_factor[j]
        before <- if (d$acquired_disposed[j] %in% "disposed") h + n else h - n
        k <- which(abs(value - before) <= 1)
        if (!length(k)) k <- which(abs(value - h) <= 1)
        if (!length(k) && length(value)) {
          gap <- abs(value - before) / pmax(abs(before), 1)
          k <- which(gap == min(gap) & gap <= 0.1)
        }
        if (length(k)) { k <- k[length(k)]; value[k] <- h; at[k] <- j } else { value <- c(value, h); at <- c(at, j) }
      }
      at
    }), use.names = FALSE)
    d <- d[sort(keep), ]
  } else d$conversion_rate <- numeric(nrow(d))
  plain$conversion_rate <- rep(1, nrow(plain))
  x <- rbind(plain, d)
  out <- x[x$shares_held > 0, ]
  attr(out, "zero") <- x[x$shares_held <= 0, intersect(c("input_index", "person", "owner_cik", "insider_id", "accession", "security", "held", "held_on", "filed", "acquired_disposed", "role"), names(x))]
  out
}

# Shares of the whole company in terms of its main traded class. CRSP has the traded classes on
# the date. Compustat's quarterly count has every class; what CRSP lacks is the untraded shares.
.insider_company_shares <- function(con, x, now) {
  x$company_shares <- rep(NA_real_, nrow(x)); x$company_shares_note <- rep(NA_character_, nrow(x))
  x$untraded <- rep(NA_real_, nrow(x)); x$other_classes <- rep(NA_real_, nrow(x)); x$class_rate <- rep(1, nrow(x))
  x$economic_shares <- x$shares * x$conversion_rate
  if (!NROW(now)) return(x)
  stock <- DBI::SQL(getOption("wrds.crsp_stock", "crsp_q_stock"))
  links <- DBI::SQL(getOption("wrds.crsp_ccm", "crsp_q_ccm"))
  pairs <- unique(now[c("permco", "as_of")])
  values <- DBI::SQL(paste(glue::glue_sql("({now$permco}::integer, {now$permno}::integer, {now$as_of}::date)", .con = con), collapse = ", "))
  # The newest quarter reported by the date, and CRSP's count for each traded class at that quarter's end.
  q <- tryCatch(.insider_query(con, glue::glue_sql("
    WITH i(permco, permno, day) AS (VALUES {values}),
    r AS (SELECT DISTINCT ON (i.permco, i.day) i.permco, i.day, f.datadate, f.cshoq::double precision * 1e6 AS total,
        lead(f.cshoq::double precision * 1e6) OVER (PARTITION BY i.permno, i.day ORDER BY f.datadate DESC, f.cshoq DESC) AS before
      FROM i JOIN {links}.ccmxpf_lnkhist l ON l.lpermno = i.permno AND l.linktype IN ('LC', 'LU', 'LS')
        AND i.day BETWEEN coalesce(l.linkdt, '-infinity'::date) AND coalesce(l.linkenddt, 'infinity'::date)
      JOIN comp.fundq f ON f.gvkey = l.gvkey AND f.indfmt = 'INDL' AND f.consol = 'C' AND f.datafmt = 'STD' AND f.popsrc = 'D'
        AND f.cshoq > 0 AND f.datadate BETWEEN i.day - 400 AND i.day AND coalesce(f.rdq, f.datadate + 90) <= i.day
      ORDER BY i.permco, i.day, f.datadate DESC, f.cshoq DESC)
    SELECT DISTINCT ON (i.permno, r.day) r.permco, r.day, r.datadate, r.total, r.before, i.permno, m.shrout::double precision * 1000 AS so_then,
      m.dlycumfacshr::double precision AS f_then
    FROM r JOIN i ON i.permco = r.permco AND i.day = r.day
      LEFT JOIN {stock}.dsf_v2 m ON m.permno = i.permno AND m.dlycaldt BETWEEN r.datadate - 10 AND r.datadate AND m.shrout > 0 AND m.tradingstatusflg <> 'X'
    ORDER BY i.permno, r.day, m.dlycaldt DESC NULLS LAST", .con = con)), error = function(e) {
      message("Could not read Compustat share counts: ", conditionMessage(e)); NULL })
  if (NROW(q)) { q$day <- as.Date(q$day); q$datadate <- as.Date(q$datadate) }
  for (j in seq_len(nrow(pairs))) {
    o <- now[now$permco == pairs$permco[j] & now$as_of == pairs$as_of[j], ]
    base <- o[which.max(o$so), ]
    # Classes of equal value trade at similar prices. Berkshire's A is worth 1,500 B.
    rate <- o$price / base$price
    rate <- ifelse(is.na(rate) | (rate > 2 / 3 & rate < 1.5), 1, signif(rate, 2))
    traded <- sum(o$so * rate)
    w <- which(x$permco %in% pairs$permco[j] & x$as_of == pairs$as_of[j])
    total <- traded; untraded <- 0; note <- NA_character_
    c_ <- if (NROW(q)) q[q$permco == pairs$permco[j] & q$day == pairs$as_of[j], ] else NULL
    if (NROW(c_) && all(!is.na(c_$so_then))) {
      c_ <- c_[match(o$permno, c_$permno), ]
      then <- sum(c_$so_then * rate, na.rm = TRUE)
      # Compustat seldom restates for a split after the quarter ends. When it has, put CRSP on the same terms.
      split <- c_$f_then[which.max(o$so)] / base$f
      # A large split is plain even with an untraded class. A small one must match closely.
      size <- c_$total[1L] / (then * split)
      restated <- !is.na(split) && !is.na(size) && split > 1.05 && size > 0.98 && (size < 1.02 || split >= 3)
      gap <- if (restated) c_$total[1L] / split - then else c_$total[1L] - then
      # CRSP has not moved since that quarter began, and the two agreed the quarter before: CRSP is behind.
      behind <- nrow(o) == 1L && c_$so_then[1L] == o$so && split %in% 1 && !is.na(c_$before[1L]) &&
        abs(c_$before[1L] / then - 1) < 0.01 && abs(c_$total[1L] / then - 1) > 0.01 && c_$total[1L] / then > 0.5
      if (isTRUE(behind)) {
        total <- c_$total[1L]
        note <- paste0("Compustat count at ", c_$datadate[1L], "; CRSP's was probably out of date (",
          format(traded, big.mark = ",", scientific = FALSE), ")")
      } else if (!is.na(gap) && !is.na(split) && gap > 0.01 * then) {
        untraded <- gap * split
        total <- traded + untraded
        note <- paste0("includes untraded shares at ", c_$datadate[1L])
      }
    } else note <- "traded classes only; no Compustat count"
    x$company_shares[w] <- total; x$company_shares_note[w] <- note; x$untraded[w] <- untraded
    i <- match(x$class[w], o$class)
    x$class_rate[w] <- ifelse(is.na(i), 1, rate[i])
    # A traded class worth several of the main one, such as Berkshire's A, is what converts.
    if (any(rate > 1)) {
      d <- w[x$kind[w] == "derivative"]
      x$conversion_rate[d] <- 1; x$class_rate[d] <- max(rate)
      x$other_classes[d] <- (o$so * rate)[which.max(rate)]
    }
  }
  x$economic_shares <- x$shares * x$conversion_rate * x$class_rate
  x
}

# Compare each executive with the newest proxy statement filed by the date (ExecuComp).
# The proxy number is updated for splits and for trades since. Nothing is replaced here.
# Companies not in CRSP on the date, such as those traded over the counter: Compustat's count and split factor.
.insider_unlisted <- function(con, x, company) {
  need <- which(is.na(x$company_shares))
  if (!length(need)) return(x)
  links <- DBI::SQL(getOption("wrds.crsp_ccm", "crsp_q_ccm"))
  stock <- DBI::SQL(getOption("wrds.crsp_stock", "crsp_q_stock"))
  ask <- merge(unique(data.frame(input_index = x$input_index[need], day = x$as_of[need])), company$codes, by = "input_index")
  ask <- unique(ask[c("input_index", "day", "permco", "cusip6")])
  if (!nrow(ask)) return(x)
  values <- DBI::SQL(paste(glue::glue_sql("({ask$input_index}::integer, {ask$day}::date, {ask$permco}::integer, {ask$cusip6}::text)",
    .con = con), collapse = ", "))
  q <- tryCatch(.insider_query(con, glue::glue_sql("
    WITH i(input_index, day, permco, cusip6) AS (VALUES {values}),
    g AS (SELECT i.input_index, i.day, l.gvkey FROM i JOIN {stock}.stocknames_v2 n ON n.permco = i.permco
        JOIN {links}.ccmxpf_lnkhist l ON l.lpermno = n.permno AND l.linktype IN ('LC', 'LU', 'LS')
      UNION SELECT i.input_index, i.day, s.gvkey FROM i JOIN comp.security s ON left(s.cusip, 6) = i.cusip6)
    SELECT DISTINCT g.input_index, g.gvkey, f.datadate, f.cshoq::double precision * 1e6 AS total, f.ajexq::double precision AS factor,
      (c.dldte IS NULL OR c.dldte > g.day) AS alive, (f.datadate >= g.day - 400 AND coalesce(f.rdq, f.datadate + 90) <= g.day) AS newest
    FROM g JOIN comp.company c ON c.gvkey = g.gvkey JOIN comp.fundq f ON f.gvkey = g.gvkey AND f.indfmt = 'INDL' AND f.consol = 'C' AND f.datafmt = 'STD' AND f.popsrc = 'D'
      AND f.cshoq > 0 AND f.datadate BETWEEN g.day - 8000 AND g.day
    ORDER BY g.input_index, f.datadate DESC", .con = con)), error = function(e) {
      message("Could not read Compustat share counts: ", conditionMessage(e)); NULL })
  if (!NROW(q)) return(x)
  q$datadate <- as.Date(q$datadate)
  for (c_ in unique(x$input_index[need])) {
    k <- q[q$input_index == c_, ]
    last <- k[k$newest %in% TRUE, ]
    old <- !nrow(last)
    # A company that stopped reporting but still exists: its last known count.
    if (old) last <- k[k$alive %in% TRUE, ]
    if (!nrow(last)) next
    last <- last[1L, ]
    k <- k[k$gvkey == last$gvkey & !is.na(k$factor) & k$factor > 0, ]
    w <- need[x$input_index[need] == c_]
    # Compustat's factor at the first quarter-end after the report.
    for (j in w) {
      later <- k[k$datadate >= x$held_on[j], ]
      f <- if (nrow(later) && !is.na(last$factor) && last$factor > 0) later$factor[which.min(later$datadate)] / last$factor else 1
      x$split_factor[j] <- f
      x$shares[j] <- x$shares_reported[j] * f
    }
    x$economic_shares[w] <- x$shares[w] * x$conversion_rate[w]
    x$company_shares[w] <- last$total; x$untraded[w] <- 0
    x$company_shares_note[w] <- paste0("not in CRSP; ", if (old) "last known Compustat count, " else "Compustat count at ", last$datadate)
  }
  x
}

.insider_proxy <- function(con, out, company, forms) {
  if (!nrow(out) || !nrow(company$codes)) return(NULL)
  links <- DBI::SQL(getOption("wrds.crsp_ccm", "crsp_q_ccm"))
  stock <- DBI::SQL(getOption("wrds.crsp_stock", "crsp_q_stock"))
  base <- as.data.frame(out[!duplicated(out$input_index), c("input_index", "input_id", "as_of", "company_shares")])
  ask <- unique(merge(base, company$codes[c("input_index", "permco")]))
  ask <- ask[!is.na(ask$permco), ]
  if (!nrow(ask)) return(NULL)
  values <- DBI::SQL(paste(glue::glue_sql("({ask$input_index}::integer, {ask$permco}::integer, {ask$as_of}::date)", .con = con), collapse = ", "))
  # The first annual proxy after the fiscal year ends. If none is found, allow 180 days.
  p <- tryCatch(.insider_query(con, glue::glue_sql("
    WITH i(input_index, permco, day) AS (VALUES {values}),
    g AS (SELECT DISTINCT i.input_index, i.day, l.gvkey, c.cik FROM i JOIN {stock}.stocknames_v2 n ON n.permco = i.permco
      JOIN {links}.ccmxpf_lnkhist l ON l.lpermno = n.permno AND l.linktype IN ('LC', 'LU', 'LS')
        AND i.day BETWEEN coalesce(l.linkdt, '-infinity'::date) AND coalesce(l.linkenddt, 'infinity'::date)
      JOIN comp.company c ON c.gvkey = l.gvkey),
    y AS (SELECT DISTINCT g.input_index, g.day, g.gvkey, f.fyear, coalesce(
        (SELECT min(w.fdate) FROM wrdssec.wrds_forms w WHERE w.cik = g.cik AND w.form IN ('DEF 14A', 'DEF 14C')
          AND w.fdate BETWEEN f.datadate + 1 AND f.datadate + 300), f.datadate + 180) AS proxy_filed
      FROM g JOIN comp.funda f ON f.gvkey = g.gvkey AND f.indfmt = 'INDL' AND f.datafmt = 'STD' AND f.consol = 'C' AND f.popsrc = 'D'
        AND f.datadate BETWEEN g.day - 900 AND g.day)
    SELECT DISTINCT ON (y.input_index, a.execid) y.input_index, a.exec_fullname AS executive, a.exec_lname AS last, a.exec_fname AS first,
      a.year AS proxy_year, y.proxy_filed, a.shrown_excl_opts::double precision * 1000 AS proxy_reported
    FROM y JOIN comp_execucomp.anncomp a ON a.gvkey = y.gvkey AND a.year = y.fyear AND a.shrown_excl_opts > 0
    WHERE y.proxy_filed BETWEEN y.day - 550 AND y.day
    ORDER BY y.input_index, a.execid, a.year DESC", .con = con)), error = function(e) {
      message("Could not read proxy data: ", conditionMessage(e)); NULL })
  if (!NROW(p)) return(NULL)
  p$proxy_filed <- as.Date(p$proxy_filed)
  # Proxies count shares a few weeks before filing. The exact day is not in the data.
  p$counted_on <- p$proxy_filed - 30L
  # Everyone who filed a form, found or not in the holdings.
  f <- unique(data.frame(input_index = forms$input_index, insider = forms$insider,
    person = ifelse(is.na(forms$owner_cik), paste0("LSEG ", forms$insider_id), forms$owner_cik)))
  word <- function(v) gsub("[^A-Z]", "", toupper(v))
  # LSEG usually puts the last name first, but not always.
  a <- word(sub("\\s.*", "", f$insider)); b <- word(sub("^\\S+\\s*", "", f$insider))
  f$key <- paste(f$input_index, a, substr(b, 1L, 3L))
  p$last_name <- word(sub(",.*", "", p$last))
  p$key <- paste(p$input_index, p$last_name, substr(word(p$first), 1L, 3L))
  swap <- paste(f$input_index, b, substr(a, 1L, 3L))
  f$key <- ifelse(!f$key %in% p$key & swap %in% p$key, swap, f$key)
  p <- p[!p$key %in% p$key[duplicated(p$key)], ]
  if (!nrow(p)) return(NULL)
  o <- as.data.frame(out)
  o$person <- ifelse(is.na(o$owner_cik), paste0("LSEG ", o$insider_id), o$owner_cik)
  key_of <- function(index, person) f$key[match(paste(index, person), paste(f$input_index, f$person))]
  o$key <- key_of(o$input_index, o$person)
  total <- function(rows) { v <- tapply(o$economic_shares[rows], o$key[rows], sum); v <- unname(v[p$key]); ifelse(is.na(v), 0, v) }
  p$form_shares <- total(o$counted)
  # Shares this person reports that are counted under someone else.
  p$counted_elsewhere <- total(grepl("^same (block|number of shares) as ", o$why_not) & !grepl("this person", o$why_not))
  p$insider <- f$insider[match(p$key, f$key)]
  p$input_id <- base$input_id[match(p$input_index, base$input_index)]
  p$as_of <- base$as_of[match(p$input_index, base$input_index)]
  p$company_shares <- base$company_shares[match(p$input_index, base$input_index)]
  p$permco <- ask$permco[match(p$input_index, ask$input_index)]
  # Trades after the proxy's count. Turning Class B into Class A nets to zero.
  t <- as.data.frame(forms)
  t$as_of <- base$as_of[match(t$input_index, base$input_index)]
  t$key <- key_of(t$input_index, ifelse(is.na(t$owner_cik), paste0("LSEG ", t$insider_id), t$owner_cik))
  t$since <- p$counted_on[match(t$key, p$key)]
  t <- t[(t$kind == "stock" | .insider_convertible(t)) & !is.na(t$shares) & !is.na(t$acquired_disposed) & !t$amended &
    !t$code %in% c("3", "8") & !is.na(t$trade_date) & !is.na(t$since), ]
  t <- t[t$trade_date > t$since & t$trade_date <= t$as_of, ]
  same <- c("permco", "as_of", "kind", "security", "underlying", "held_on", "shares_held", "shares", "key")
  q <- data.frame(permco = p$permco, as_of = p$as_of, kind = "stock", security = NA_character_, underlying = NA_character_,
    held_on = p$counted_on, shares_held = p$proxy_reported, shares = NA_real_, key = p$key)
  if (nrow(t)) {
    t$held_on <- t$trade_date
    t$shares_held <- t$shares * ifelse(t$acquired_disposed == "acquired", 1, -1)
    q <- rbind(q, t[same])
  }
  adj <- .insider_shares(con, q, company)
  n <- nrow(p)
  net <- if (nrow(q) > n) tapply(adj$shares[-seq_len(n)], adj$key[-seq_len(n)], sum) else numeric()
  p$trades_since <- unname(net[p$key]); p$trades_since[is.na(p$trades_since)] <- 0
  p$proxy_shares <- pmax(0, adj$shares[seq_len(n)] + p$trades_since)
  # Only forms that show too few: a proxy number may cover one class, so too many is expected.
  p$gap <- pmax(0, p$proxy_shares - p$form_shares - p$counted_elsewhere)
  p$forms_look_low <- p$gap / p$proxy_shares > 0.1 & p$gap / p$company_shares > 0.01
  p$forms_look_low[is.na(p$forms_look_low)] <- FALSE
  tibble::as_tibble(p[c("input_index", "input_id", "executive", "insider", "form_shares", "counted_elsewhere", "proxy_shares", "gap",
    "forms_look_low", "proxy_reported", "trades_since", "proxy_year", "proxy_filed", "counted_on", "last_name", "key")])
}

.insider_convertible <- function(x) x$kind == "derivative" & x$security %in% c("UKN", "COM", "COM A", "COM B", "COM C", "CVP",
  "PFD", "PFD A", "PFD B", "PFD C", "CVS") & (is.na(x$price) | x$price == 0)

# Add the shares that the proxy statement shows and the forms do not.
#
#   h <- insider_holdings("META", "2024-06-30")
#   filled <- fill_insider_gaps(h)
#   attr(filled, "gaps")      each gap, filled or not, and why
#
# Executives in ExecuComp only. Added rows have kind "proxy".
fill_insider_gaps <- function(holdings) {
  if (!is.data.frame(holdings) || is.null(attr(holdings, "coverage")) || !all(c("counted", "economic_shares", "untraded_shares") %in% names(holdings))) {
    stop("Use the table from insider_holdings(), before filtering or joining it.", call. = FALSE)
  }
  if (any(holdings$kind == "proxy")) stop("These gaps are already filled.", call. = FALSE)
  check <- attr(holdings, "proxy_check")
  gaps <- if (NROW(check)) check[check$forms_look_low, ] else NULL
  if (!NROW(gaps)) {
    message(if (NROW(check)) "No gaps to fill." else "ExecuComp has no proxy numbers for these companies and dates.")
    attr(holdings, "gaps") <- tibble::tibble()
    return(holdings)
  }
  out <- as.data.frame(holdings)
  gaps <- gaps[order(gaps$input_index, -gaps$gap), ]
  gaps$filled <- FALSE; gaps$why_not <- NA_character_
  for (j in seq_len(nrow(gaps))) {
    g <- gaps[j, ]
    rows <- out[out$input_index == g$input_index, ]
    k <- rows[rows$counted, ]
    mine <- rows$insider %in% g$insider
    others <- k[!k$insider %in% g$insider, ]
    each <- tapply(others$economic_shares, others$insider, sum)
    near <- names(each)[abs(each - g$gap) <= 0.05 * g$gap | abs(each - g$proxy_shares) <= 0.05 * g$proxy_shares]
    groups <- stats::na.omit(unique(rows$group[mine]))
    # A relative with the same last name may share the block. If this person files forms too, only a large relative matters.
    kin <- names(each)[sub("[^A-Z].*", "", toupper(names(each))) == g$last_name & (is.na(g$insider) | each >= g$gap / 2)]
    together <- unique(others$insider[others$group %in% groups])
    size <- rows$company_shares[1L]
    left <- rows$untraded_shares[1L] - sum(k$economic_shares[k$kind %in% c("derivative", "proxy") | k$outstanding_note %in% "this class is not traded"])
    why <- if (length(near)) paste0("about the same as ", near[1L]) else
      if (length(together)) paste0("files with ", together[1L], ", whose shares are counted") else
      if (length(kin)) paste0("may be, or share with, ", kin[1L]) else
      if (!is.na(size) && sum(k$economic_shares) + g$gap > size) "would pass 100% of the company" else
      if (!is.na(left) && rows$untraded_shares[1L] > 0 && g$gap > 1.05 * left + 0.02 * rows$untraded_shares[1L])
        "more than the untraded shares left" else NA_character_
    gaps$why_not[j] <- why
    if (!is.na(why)) next
    gaps$filled[j] <- TRUE
    row <- rows[1L, ]
    row[setdiff(names(row), c("input_index", "input_id", "as_of", "company", "company_shares", "company_shares_note", "untraded_shares"))] <- NA
    row$insider <- if (is.na(g$insider)) toupper(g$executive) else g$insider
    if (any(mine)) row[c("role", "role_code", "insider_id", "owner_cik")] <- rows[which(mine)[1L], c("role", "role_code", "insider_id", "owner_cik")]
    if (is.na(row$insider_id)) row$insider_id <- paste("proxy", g$executive)
    row$kind <- "proxy"; row$security <- "from proxy"; row$held <- "not stated"; row$counted <- TRUE
    row$shares <- row$economic_shares <- g$gap
    row$percent <- 100 * g$gap / size
    row$held_on <- g$counted_on; row$filed <- g$proxy_filed
    row$years_old <- round(as.numeric(row$as_of - row$held_on) / 365.25, 1)
    out <- rbind(out, row)
  }
  keep <- c("coverage", "source", "proxy_check", "class_totals")
  old <- attributes(holdings)[keep]
  out <- out[order(out$input_index, -out$counted, -out$economic_shares), ]
  out <- .insider_totals(tibble::as_tibble(out))
  for (name in setdiff(keep, "source")) attr(out, name) <- old[[name]]
  attr(out, "source") <- paste0(old$source, "; proxy statements (ExecuComp)")
  gaps$key <- NULL; gaps$last_name <- NULL
  attr(out, "gaps") <- gaps[c("input_index", "input_id", "executive", "filled", "why_not", setdiff(names(gaps),
    c("input_index", "input_id", "executive", "filled", "why_not")))]
  message("Filled ", sum(gaps$filled), " of ", nrow(gaps), " gaps. See attr(result, \"gaps\").")
  out
}

# Mark rows that repeat shares already counted.
# Big blocks that cannot all be real: nearly the same number under two names, or more than 100% of the company.
.insider_impossible <- function(x) {
  size <- x$economic_shares / x$company_shares
  if (!length(size)) return(x)
  drop <- function(rows, why) { x$counted[rows] <<- FALSE; x$why_not[rows] <<- why }
  # The newer line stays; on the same day, the larger.
  better <- function(i, j) if (x$held_on[i] != x$held_on[j]) x$held_on[i] > x$held_on[j] else x$economic_shares[i] >= x$economic_shares[j]
  for (c_ in unique(x$input_index)) {
    live <- function(least) { g <- which(x$input_index == c_ & x$counted & !is.na(size) & size >= least); g[order(-size[g])] }
    # 10% of the company or more, and within 1%. Two people must be within 0.1%, as founders can hold similar amounts.
    g <- live(0.1)
    for (i in g) for (j in g[g > i | g < i]) {
      if (i == j || !x$counted[i] || !x$counted[j] || x$person[i] == x$person[j]) next
      if (x$held[i] == "direct" && x$held[j] == "direct" && !(x$entity[i] && x$entity[j])) next
      near <- if (x$entity[i] || x$entity[j]) 0.01 else 0.001
      if (abs(size[i] / size[j] - 1) > near) next
      lose <- if (better(i, j)) j else i
      drop(lose, paste0("nearly the same number of shares as ", x$insider[setdiff(c(i, j), lose)]))
    }
    # One owner's lines, direct and indirect, cannot pass 100%. The larger includes the other.
    g <- live(0.05)
    for (own in split(g, x$person[g])) if (length(own) > 1L && sum(size[own]) > 1) {
      keep <- own[which.max(size[own])]
      drop(setdiff(own, keep), "with this person's larger line, over 100% of the company")
    }
    # Over 100% in all: drop one owner's older line first.
    over <- function() sum(size[x$input_index == c_ & x$counted], na.rm = TRUE) > 1
    if (over()) {
      g <- live(0.05); g <- g[x$entity[g]]
      for (own in split(g, x$person[g])) if (length(own) > 1L && over()) {
        own <- own[order(x$held_on[own], size[own], decreasing = TRUE)]
        drop(own[-1L][x$held_on[own[1L]] - x$held_on[own[-1L]] > 365], "this owner's older line; the company's total was over 100%")
      }
    }
    # Two owners cannot pass 100% either.
    repeat {
      g <- live(0.05)
      who <- tapply(size[g], x$person[g], sum)
      if (length(who) < 2L) break
      top <- names(sort(who, decreasing = TRUE))[1:2]
      if (sum(who[top]) <= 1) break
      a <- g[x$person[g] == top[1L]]; b <- g[x$person[g] == top[2L]]
      newer <- better(a[which.max(x$held_on[a])], b[which.max(x$held_on[b])])
      lose <- if (newer) b else a
      drop(lose, paste0("with ", x$insider[if (newer) a[1L] else b[1L]], ", over 100% of the company"))
    }
    # Still over 100%: funds that share a name.
    if (over()) {
      g <- live(0.01); g <- g[x$entity[g]]
      first <- sub("^(THE|NEW) ", "", toupper(x$insider[g])); first <- sub("[^A-Z&].*", "", first)
      common <- c("CAPITAL", "INVESTMENT", "INVESTMENTS", "PARTNERS", "AMERICAN", "GLOBAL", "NATIONAL", "FIRST", "FUND", "HOLDINGS", "TRUST")
      for (f in unique(first[nchar(first) >= 6L & !first %in% common])) {
        m <- g[first == f]; m <- m[x$counted[m]]
        if (length(unique(x$person[m])) < 2L || !over()) next
        newest <- m[order(x$held_on[m], size[m], decreasing = TRUE)][1L]
        drop(m[x$person[m] != x$person[newest]], paste0("related name to ", x$insider[newest], "; the company's total was over 100%"))
      }
    }
  }
  x
}

.insider_count_once <- function(x) {
  x$counted <- rep(TRUE, nrow(x)); x$why_not <- rep(NA_character_, nrow(x)); x$review <- rep(NA_character_, nrow(x))
  if (!nrow(x)) return(x)
  drop <- function(rows, why) {
    rows <- rows[x$counted[rows]]
    x$counted[rows] <<- FALSE
    x$why_not[rows] <<- why
  }
  over <- function(a, b) !is.na(b) & a > b
  drop(which(x$shares >= 1e11 | over(x$shares, x$shares_outstanding) | over(x$economic_shares, x$company_shares)), "more than all shares outstanding")
  drop(which(x$kind == "derivative" & is.na(x$company_shares)), "converts into stock; company share count not known")
  # Some old records leave out the class or direct/indirect. Use the person's fuller line if there is one.
  vague <- is.na(x$security) | x$held == "not stated"
  fuller <- unique(paste(x$input_index, x$person)[x$counted & !vague])
  drop(which(vague & paste(x$input_index, x$person) %in% fuller), "no class or direct/indirect given; this person has a fuller line")
  # A joint group's block: its funds' shares and its members' indirect shares. Keep the newest report.
  # A person's own direct shares are separate.
  block <- which(x$counted & !is.na(x$group) & (x$entity | x$held != "direct"))
  for (g in split(block, paste(x$group[block], x$security[block]))) {
    if (length(g) < 2L || length(unique(x$person[g])) < 2L) next
    # A person's small indirect line, such as a spouse's shares, is not the funds' block.
    each <- tapply(x$shares[g], x$person[g], sum)
    funds <- x$person[g][x$entity[g]]
    small <- integer()
    if (length(funds)) {
      small <- g[!x$entity[g] & each[x$person[g]] < 0.1 * max(each[unique(funds)])]
      g <- setdiff(g, small)
    }
    # The cutoff is a guess, so flag the case where it decides: the small line is newer than the fund's.
    newest <- max(x$held_on[g])
    flag <- small[x$held_on[small] > newest]
    if (length(flag)) {
      x$review[flag] <- paste0("newer than ", x$insider[g[which.max(x$held_on[g])]], "'s block but under a tenth of it; counted separately")
      kept <- g[x$person[g] == x$person[g[order(x$held_on[g], x$filed[g], x$shares[g], decreasing = TRUE)][1L]]]
      x$review[kept] <- paste0(x$insider[flag[which.max(x$held_on[flag])]], " filed later with under a tenth of this; the fund may have sold")
    }
    if (length(unique(x$person[g])) < 2L) next
    # All lines from the person who reported last.
    last <- g[order(x$held_on[g], x$filed[g], x$shares[g], decreasing = TRUE)][1L]
    drop(g[x$person[g] != x$person[last]], paste0("same block as ", x$insider[last]))
  }
  # The same exact number held directly and indirectly by one person has usually moved from one to the other.
  big <- which(x$counted & x$shares >= 10000)
  for (g in split(big, paste(x$input_index[big], x$person[big], x$security[big], x$shares[big]))) {
    if (length(g) < 2L) next
    keep <- g[order(x$held_on[g], x$filed[g], decreasing = TRUE)][1L]
    drop(setdiff(g, keep), "same number of shares as this person's newer line")
  }
  # The same exact number reported by two people, at least one indirectly.
  same <- which(x$counted & x$shares >= 10000)
  for (g in split(same, paste(x$input_index[same], x$security[same], x$shares[same]))) {
    if (length(unique(x$person[g])) < 2L || all(x$held[g] == "direct")) next
    keep <- g[order(x$held[g] != "direct", -as.integer(x$held_on[g]))][1L]
    others <- g[x$person[g] != x$person[keep]]
    drop(others, paste0("same number of shares as ", x$insider[keep]))
  }
  # One person's shares of another class can appear both as stock and as a convertible. Keep the newer.
  un <- x$kind == "derivative" | x$outstanding_note %in% "this class is not traded"
  twin <- un | x$class_rate > 1
  for (g in split(which(x$counted & twin), paste(x$input_index, x$person, x$held)[x$counted & twin])) {
    if (length(unique(x$kind[g])) < 2L) next
    newest <- x$kind[g[which.max(x$held_on[g])]]
    drop(g[x$kind[g] != newest], "same class as this person's newer line")
  }
  # A class larger than the company has votes only, as in Rocket Companies' Class D.
  votes <- unique(paste(x$input_index, x$security)[which(un & x$why_not %in% "more than all shares outstanding" & x$kind == "stock")])
  drop(which(un & paste(x$input_index, x$security) %in% votes), "class is larger than the company; votes only")
  # Untraded shares cannot add up to more than exist. Newest reports first.
  for (i in unique(x$input_index[un])) {
    g <- which(x$counted & un & x$input_index == i & !is.na(x$company_shares))
    if (!length(g)) next
    room <- x$untraded[g[1L]]
    used <- 0
    for (j in g[order(-as.integer(x$held_on[g]), -x$economic_shares[g])]) {
      limit <- if (x$kind[j] == "derivative" && !is.na(x$other_classes[j])) x$other_classes[j] else room
      if (used + x$economic_shares[j] <= 1.05 * limit) used <- used + x$economic_shares[j] else
        drop(j, if (limit > 0) "more than the untraded shares left; probably repeats a newer line" else "not part of the company's share count")
    }
  }
  .insider_impossible(x)
}
