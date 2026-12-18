# Current CRSP prices. Uses CRSP's quarterly files, which are newer than the
# default crsp.msf_v2 and crsp.dsf_v2.
#
#   get_prices("AAPL", "2024-01-01", "2026-06-30")
#   get_prices(ford, "2020-01-01")                  # ford from pick_company()
#   get_prices("037833", "2024-01-01", id_type = "cusip6", daily = TRUE)
#
# IDs may be one value or many, with one start and end for all or one per ID.
get_prices <- function(ids, start, end = NULL, daily = FALSE, id_type = "auto", common_only = FALSE,
                       con = wrds_start(reference = FALSE)) {
  id_type <- match.arg(id_type, c("auto", "permno", "gvkey", "cusip6", "cusip8", "cusip9", "ticker"))
  if (is.data.frame(ids)) {
    if (!all(c("gvkey", "permno") %in% names(ids))) {
      stop("Use a table from pick_company(), or a list of IDs.", call. = FALSE)
    }
    use_permno <- !is.na(ids$permno)
    type <- ifelse(use_permno, "permno", "gvkey")
    labels <- ifelse(is.na(ids$company_name), ids$asked_for, ids$company_name)
    ids <- as.character(ifelse(use_permno, ids$permno, ids$gvkey))
  } else {
    if (is.numeric(ids)) ids <- ifelse(is.na(ids), NA, format(ids, scientific = FALSE, trim = TRUE))
    ids <- as.character(ids)
    labels <- ids
    type <- if (id_type == "auto") .wrds_price_type(ids) else rep(id_type, length(ids))
  }
  n <- length(ids)
  if (!n) stop("Give at least one ID.", call. = FALSE)
  as_date <- function(x, label) {
    if (!length(x) %in% c(1L, n)) stop("Give one ", label, " date, or one per ID.", call. = FALSE)
    x <- tryCatch(as.Date(x), error = function(e) stop(label, " must be a date like \"2024-12-31\".", call. = FALSE))
    if (anyNA(x)) stop("Every ", label, " date must be filled in.", call. = FALSE)
    rep(x, length.out = n)
  }
  from <- as_date(start, "start")
  asked_end <- !is.null(end)
  to <- as_date(if (asked_end) end else Sys.Date(), "end")
  if (any(from > to)) stop("The start date must not be after the end date.", call. = FALSE)

  key <- toupper(trimws(ids))
  shape <- c(permno = "^[0-9]{1,9}$", gvkey = "^[0-9]{1,6}$", cusip6 = "^[A-Z0-9*@#]{6}$",
             cusip8 = "^[A-Z0-9*@#]{8}$", cusip9 = "^[A-Z0-9*@#]{9}$", ticker = "^[A-Z0-9]{1,7}([-. /][A-Z])?$")
  valid <- !is.na(key) & !is.na(type) & mapply(function(k, t) t %in% names(shape) && grepl(shape[[t]], k), key, type)
  gvkeys <- which(valid & type == "gvkey")
  key[gvkeys] <- sprintf("%06d", as.integer(key[gvkeys]))
  nine <- which(valid & type == "cusip9")
  key[nine] <- substr(key[nine], 1L, 8L)

  stock <- getOption("wrds.crsp_stock", "crsp_q_stock")
  links <- getOption("wrds.crsp_ccm", "crsp_q_ccm")
  table <- paste0(stock, if (daily) ".dsf_v2" else ".msf_v2")
  last <- as.Date(.wrds_price_query(con, paste0("SELECT max(", if (daily) "dlycaldt" else "mthcaldt", ") FROM ", table))[[1L]])
  input <- data.frame(idx = seq_len(n), kind = sub("cusip9", "cusip8", type), id = key, s = from, e = to)[valid, ]
  # Up to 300 IDs per query.
  rows <- lapply(split(input, ceiling(seq_len(nrow(input)) / 300)), function(batch) {
    .wrds_price_query(con, .wrds_prices_sql(con, batch, stock, links, daily))
  })
  rows <- tibble::as_tibble(dplyr::bind_rows(c(list(.wrds_prices_empty()), rows)))
  if (common_only) rows <- rows[rows$us_common %in% TRUE, ]
  # Tidy units: CRSP stores shares and market value in thousands.
  rows$shares_outstanding <- rows$shares_outstanding * 1000
  rows$market_cap <- rows$market_cap * 1000
  rows$adj_price <- rows$price / ifelse(rows$price_factor > 0, rows$price_factor, NA)
  rows$adj_shares <- rows$shares_outstanding * ifelse(rows$share_factor > 0, rows$share_factor, NA)
  rows$input_id <- ids[rows$input_index]
  rows <- rows[order(rows$input_index, rows$permno, rows$date),
    c("input_index", "input_id", "permno", "permco", "date", "ticker", "cusip8", "price", "price_type", "return",
      "return_no_dividends", "volume", "shares_outstanding", "market_cap", "adj_price", "adj_shares",
      "price_factor", "share_factor", "us_common", "delisted", "return_note")]

  count <- tabulate(rows$input_index, n)
  coverage <- tibble::tibble(input_index = seq_len(n), input_id = ids, id_type = type, start = from, end = to,
    rows = count, status = ifelse(!valid, "not a usable ID", ifelse(count > 0L, "found", "no prices")))
  attr(rows, "coverage") <- coverage
  attr(rows, "source") <- paste0("CRSP ", table, ", data through ", last)
  missed <- labels[coverage$status != "found"]
  if (length(missed)) {
    warning("No prices for ", length(missed), " of ", n, ": ", paste(utils::head(missed, 5L), collapse = ", "),
            if (length(missed) > 5L) ", ...", ". See attr(result, \"coverage\").", call. = FALSE)
  }
  if (asked_end && isTRUE(any(to > last))) {
    warning("CRSP prices end on ", last, ". Later dates are not available yet.", call. = FALSE)
  }
  rows
}

.wrds_price_query <- function(con, sql) DBI::dbGetQuery(con, sql)

# Guess the ID type only when there is one sensible answer.
.wrds_price_type <- function(ids) {
  k <- toupper(trimws(ids))
  digits <- grepl("^[0-9]+$", k)
  unclear <- which(digits & nchar(k) == 6L)
  if (length(unclear)) {
    stop("\"", ids[unclear[1L]], "\" could be a GVKEY or a six-digit CUSIP. ",
         "Add id_type = \"gvkey\" or id_type = \"cusip6\".", call. = FALSE)
  }
  cusip <- grepl("^[A-Z0-9*@#]+$", k) & grepl("[0-9]", k)
  ifelse(is.na(k), NA_character_,
    ifelse(digits & nchar(k) <= 5L, "permno", ifelse(cusip & nchar(k) %in% c(6L, 8L, 9L), paste0("cusip", nchar(k)),
      ifelse(grepl("^[A-Z]{1,5}([-. /][A-Z])?$", k), "ticker", NA_character_))))
}

.wrds_prices_empty <- function() data.frame(input_index = integer(), permno = integer(), permco = integer(),
  date = as.Date(character()), ticker = character(), cusip8 = character(), price = numeric(), price_type = character(),
  return = numeric(), return_no_dividends = numeric(), volume = numeric(), shares_outstanding = numeric(),
  market_cap = numeric(), price_factor = numeric(), share_factor = numeric(), us_common = logical(), delisted = logical(),
  return_note = character())

.wrds_prices_sql <- function(con, batch, stock, links, daily) {
  values <- DBI::SQL(paste(glue::glue_sql(
    "({batch$idx}::integer, {batch$kind}::text, {batch$id}::text, {batch$s}::date, {batch$e}::date)", .con = con), collapse = ", "))
  p <- if (daily) "dly" else "mth"
  has <- function(kind) any(batch$kind == kind)
  names_table <- paste0(stock, ".stocknames_v2")
  parts <- c(
    if (has("permno")) "SELECT idx, id::integer AS permno, s, e FROM input WHERE kind = 'permno'",
    # A company link counts only on the dates it was valid.
    if (has("gvkey")) paste0("SELECT i.idx, l.lpermno, greatest(i.s, l.linkdt), least(i.e, l.linkenddt)
      FROM input i JOIN ", links, ".ccmxpf_lnkhist l ON l.gvkey = i.id AND l.linktype IN ('LC', 'LU', 'LS') AND l.lpermno > 0
       AND (l.linkdt IS NULL OR l.linkdt <= i.e) AND (l.linkenddt IS NULL OR l.linkenddt >= i.s)
      WHERE i.kind = 'gvkey'"),
    # A CUSIP names the stock, so its whole history in the range is returned.
    if (has("cusip8")) paste0("SELECT DISTINCT i.idx, n.permno, i.s, i.e FROM input i JOIN ", names_table, " n
       ON n.cusip = i.id WHERE i.kind = 'cusip8'"),
    if (has("cusip6")) paste0("SELECT DISTINCT i.idx, n.permno, i.s, i.e FROM input i JOIN ", names_table, " n
       ON left(n.cusip, 6) = i.id WHERE i.kind = 'cusip6'"),
    # A ticker means the last stock to use it in the range. Reused tickers are common.
    if (has("ticker")) paste0("SELECT idx, permno, s, e FROM (
       SELECT DISTINCT i.idx, n.permno, i.s, i.e, rank() OVER (PARTITION BY i.idx ORDER BY n.nameenddt DESC) AS r
       FROM input i JOIN ", names_table, " n ON n.namedt <= i.e AND n.nameenddt >= i.s
        AND (n.ticker = i.id OR (i.id ~ '^[A-Z0-9]+[-. /][A-Z]$' AND n.ticker = left(i.id, length(i.id) - 2)
                                 AND n.shareclass = right(i.id, 1)))
       WHERE i.kind = 'ticker') t WHERE r = 1"))
  # Codes are explained in CRSP's metaflaginfo table.
  note <- if (daily) {
    "CASE WHEN m.dlydelflg = 'Y' AND m.dlyret IS NULL THEN 'delisting return missing'
      WHEN m.dlydelflg = 'Y' THEN 'delisting return' END"
  } else {
    "CASE m.mthdelflg WHEN 'A' THEN 'includes delisting return' WHEN 'P' THEN 'includes delisting return'
      WHEN 'V' THEN 'includes part of delisting return' WHEN 'G' THEN 'leaves out delisting return'
      WHEN 'M' THEN 'delisting return missing'
      ELSE CASE m.mthretflg WHEN 'NS' THEN 'starts partway through the month' END END"
  }
  DBI::SQL(paste0("WITH input(idx, kind, id, s, e) AS (VALUES ", values, "),
    map(idx, permno, s, e) AS (", paste(parts, collapse = " UNION "), ")
    SELECT DISTINCT map.idx AS input_index, m.permno, m.permco, m.", p, "caldt AS date, m.ticker, m.cusip AS cusip8,
      CASE WHEN m.", p, "prcflg <> 'DA' THEN m.", p, "prc::double precision END AS price,
      CASE m.", p, "prcflg WHEN 'TR' THEN 'trade' WHEN 'BA' THEN 'bid-ask average'
        WHEN 'DP' THEN 'delisting price' WHEN 'DA' THEN 'none: delisting payout' WHEN 'DM' THEN 'none: delisting value missing'
        WHEN 'MP' THEN 'none: missing' WHEN 'SU' THEN 'none: trading suspended' WHEN 'NT' THEN 'none: not tracked' ELSE m.", p, "prcflg END AS price_type,
      m.", p, "ret::double precision AS return, m.", p, "retx::double precision AS return_no_dividends,
      m.", p, "vol::double precision AS volume, m.shrout::double precision AS shares_outstanding,
      m.", p, "cap::double precision AS market_cap, m.", p, "cumfacpr::double precision AS price_factor,
      m.", p, "cumfacshr::double precision AS share_factor,
      (m.sharetype = 'NS' AND m.securitytype = 'EQTY' AND m.securitysubtype = 'COM' AND m.usincflg = 'Y'
        AND m.issuertype IN ('ACOR', 'CORP')) AS us_common,
      (m.", p, "delflg <> 'N') AS delisted, ", note, " AS return_note
    FROM map JOIN ", stock, if (daily) ".dsf_v2" else ".msf_v2", " m ON m.permno = map.permno
     AND m.", p, "caldt BETWEEN map.s AND map.e"))
}
