# Company discovery and provenance-preserving identifier lookup.
.wrds_id_values <- function(con, field, values) {
  values <- unique(as.character(values[!is.na(values)]))
  values <- values[nzchar(values)]
  if (!length(values)) return("FALSE")
  paste0(DBI::dbQuoteIdentifier(con, field), " IN (",
         paste(DBI::dbQuoteString(con, values), collapse = ", "), ")")
}

.wrds_id_fetch <- function(con, schema, table, fields = "*", where = "TRUE",
                           as_of = NULL, start = NULL, end = NULL, limit = NULL, order = NULL) {
  if (!is.null(as_of) && !is.null(start)) {
    date <- as.character(DBI::dbQuoteLiteral(con, as.Date(as_of)))
    bounds <- c(paste0("(", DBI::dbQuoteIdentifier(con, start), " IS NULL OR ",
                       DBI::dbQuoteIdentifier(con, start), " <= ", date, ")"))
    if (!is.null(end)) bounds <- c(bounds, paste0("(", DBI::dbQuoteIdentifier(con, end),
      " IS NULL OR ", DBI::dbQuoteIdentifier(con, end), " >= ", date, ")"))
    where <- paste0("(", where, ") AND ", paste(bounds, collapse = " AND "))
  }
  select <- if (identical(fields, "*")) "*" else paste(DBI::dbQuoteIdentifier(con, fields), collapse = ", ")
  sql <- paste("SELECT DISTINCT", select, "FROM", DBI::dbQuoteIdentifier(con,
    DBI::Id(schema = schema, table = table)), "WHERE", where)
  # Best rows first, so a row limit never drops the best match.
  if (!is.null(order)) sql <- paste0("SELECT * FROM (", sql, ") matches ORDER BY ", order)
  if (!is.null(limit)) sql <- paste(sql, "LIMIT", as.integer(limit))
  DBI::dbGetQuery(con, sql)
}

# Supplement CRAN wrds::link_ccm(): retain raw open end dates and quality fields;
# filter on WRDS before collection, and support reverse lookups.
wrds_link_ccm_history <- function(con, gvkey = NULL, permno = NULL, as_of = NULL,
                                 max_rows = 10000L) {
  if (!length(gvkey) && !length(permno)) stop("Supply gvkey or permno.", call. = FALSE)
  where <- paste(.wrds_id_values(con, "gvkey", gvkey),
                 .wrds_id_values(con, "lpermno", permno), sep = " OR ")
  .wrds_id_fetch(con, "crsp", "ccmxpf_lnkhist", where = where, as_of = as_of,
                 start = "linkdt", end = "linkenddt", limit = max_rows + 1L)
}

# Supplement CRAN wrds::link_ibes_crsp(): server-side PERMNO filtering and raw dates.
wrds_link_ibes_history <- function(con, permno, as_of = NULL, max_rows = 10000L) {
  if (!length(permno)) stop("Supply permno.", call. = FALSE)
  .wrds_id_fetch(con, "wrdsapps_link_crsp_ibes", "ibcrsphist",
    where = .wrds_id_values(con, "permno", permno), as_of = as_of,
    start = "sdate", end = "edate", limit = max_rows + 1L)
}

.wrds_id_registry <- function() list(
  company = list(schema = "comp", table = "company", key = "gvkey",
    ids = c(gvkey = "gvkey", cik = "cik", ein = "ein")),
  global_company = list(schema = "comp", table = "g_company", key = "gvkey",
    ids = c(gvkey = "gvkey", cik = "cik", ein = "ein")),
  security = list(schema = "comp", table = "security", key = "gvkey",
    ids = c(gvkey = "gvkey", compustat_iid = "iid", ticker = "tic", cusip = "cusip",
            isin = "isin", sedol = "sedol", ibes_ticker = "ibtic")),
  global_security = list(schema = "comp", table = "g_security", key = "gvkey",
    ids = c(gvkey = "gvkey", compustat_iid = "iid", ticker = "tic", cusip = "cusip",
            isin = "isin", sedol = "sedol", ibes_ticker = "ibtic")),
  ccm = list(schema = "crsp", table = "ccmxpf_lnkhist", key = "gvkey",
    start = "linkdt", end = "linkenddt",
    ids = c(gvkey = "gvkey", ccm_liid = "liid", permno = "lpermno", permco = "lpermco")),
  crsp_names = list(schema = "crsp", table = "stocknames_v2", key = "permno",
    start = "namedt", end = "nameenddt",
    ids = c(permno = "permno", permco = "permco", ticker = "ticker", cusip8 = "cusip")),
  ibes = list(schema = "wrdsapps_link_crsp_ibes", table = "ibcrsphist", key = "permno",
    start = "sdate", end = "edate",
    ids = c(permno = "permno", ibes_ticker = "ticker", cusip8 = "ncusip")),
  boardex = list(schema = "wrdsapps_link_crsp_comp_bdx", table = "bdxcrspcomplink", key = "gvkey",
    ids = c(gvkey = "gvkey", permco = "permco", boardex_companyid = "companyid")),
  factset = list(schema = "wrdsapps_link_crsp_factset", table = "fscrsplink", key = "permno",
    start = "link_bdate", end = "link_edate",
    ids = c(permno = "permno", permco = "permco", factset_fsym_id = "fsym_id",
      factset_regional_id = "fsym_regional_id", factset_security_id = "fsym_security_id",
      factset_legacy_security_id = "fs_perm_sec_id", factset_entity_id = "factset_entity_id",
      cusip = "cusip_fs", ticker_exchange = "ticker_exchange")),
  capital_iq = list(schema = "ciq_common", table = "wrds_gvkey", key = "gvkey",
    start = "startdate", end = "enddate",
    ids = c(gvkey = "gvkey", capital_iq_companyid = "companyid")),
  optionmetrics = list(schema = "wrdsapps_link_crsp_optionm", table = "opcrsphist", key = "permno",
    start = "sdate", end = "edate", ids = c(permno = "permno", optionmetrics_secid = "secid"))
)

.wrds_id_interval <- function(x, start = NULL, end = NULL) {
  from <- to <- rep(as.Date(NA), nrow(x))
  if (!is.null(start) && start %in% names(x)) from <- as.Date(x[[start]])
  if (!is.null(end) && end %in% names(x)) to <- as.Date(x[[end]])
  list(from = from, to = to)
}

.wrds_id_empty <- function() tibble::tibble(candidate_id = character(), identifier_type = character(),
  identifier = character(), source = character(), source_field = character(),
  valid_from = as.Date(character()), valid_to = as.Date(character()), date_basis = character(),
  match_path = character(), quality_flags = character())

.wrds_id_evidence <- function(x, spec, candidate_id, bridges = NULL) {
  if (!nrow(x)) return(.wrds_id_empty())
  dates <- .wrds_id_interval(x, spec$start, spec$end)
  x$.from <- dates$from; x$.to <- dates$to
  x$.path <- paste(spec$schema, spec$table, sep = ".")
  # For PERMNO-based vendors, intersect each record with its root's CCM window.
  if (!is.null(bridges) && nrow(bridges)) {
    x <- dplyr::inner_join(x, bridges, by = c("permno" = "lpermno"), relationship = "many-to-many")
    x$.from <- pmax(x$.from, as.Date(x$linkdt), na.rm = TRUE)
    x$.to <- pmin(x$.to, as.Date(x$linkenddt), na.rm = TRUE)
    x$.from[!is.finite(as.numeric(x$.from))] <- as.Date(NA)
    x$.to[!is.finite(as.numeric(x$.to))] <- as.Date(NA)
    x <- x[is.na(x$.from) | is.na(x$.to) | x$.from <= x$.to, , drop = FALSE]
    x$.path <- paste0("crsp.ccmxpf_lnkhist -> ", x$.path)
  }
  frames <- lapply(names(spec$ids), function(type) {
    field <- spec$ids[[type]]
    if (!field %in% names(x)) return(NULL)
    value <- trimws(as.character(x[[field]]))
    valid <- !is.na(value) & nzchar(value)
    if (type %in% c("permno", "permco")) valid <- valid & suppressWarnings(as.numeric(value) > 0)
    valid[is.na(valid)] <- FALSE
    flags <- intersect(c("score", "preferred", "duplicate", "linktype", "linkprim", "primaryflag",
                         "secstat", "fsym_id_kind"), names(x))
    evidence <- if (length(flags)) apply(as.data.frame(x[flags]), 1L,
      function(row) paste(paste0(flags, "=", row), collapse = "; ")) else rep("", nrow(x))
    tibble::tibble(candidate_id = candidate_id, identifier_type = type, identifier = value[valid],
      source = paste(spec$schema, spec$table, sep = "."), source_field = field,
      valid_from = x$.from[valid], valid_to = x$.to[valid],
      date_basis = if (is.null(spec$start)) "undated/current vendor record" else "source/link interval",
      match_path = x$.path[valid], quality_flags = evidence[valid])
  })
  dplyr::distinct(dplyr::bind_rows(frames))
}

# Main interface: no data or query text is sent to an external AI service.
get_identifiers <- function(query, con = wrds_start(reference = FALSE), as_of = NULL,
                            gvkey = NULL, max_candidates = 5L, fuzzy = TRUE,
                            include_global = TRUE, sources = names(.wrds_id_registry()),
                            max_rows = 10000L, timeout_ms = 60000L) {
  if (!is.character(query) || length(query) != 1L || is.na(query) || !nzchar(trimws(query)))
    stop("query must be a nonempty company name, ticker, or identifier.", call. = FALSE)
  if (!is.null(as_of)) {
    as_of <- as.Date(as_of)
    if (length(as_of) != 1L || is.na(as_of)) stop("as_of must be a single valid date.")
  }
  for (value in list(max_candidates, max_rows, timeout_ms)) {
    if (length(value) != 1L || is.na(value) || !is.finite(value) || value < 1 || value > .Machine$integer.max - 1)
      stop("Limits and timeout must be positive integers.")
  }
  registry <- .wrds_id_registry()
  unknown <- setdiff(sources, names(registry))
  if (length(unknown)) stop("Unknown sources: ", paste(unknown, collapse = ", "))
  if (!include_global) sources <- setdiff(sources, c("global_company", "global_security"))
  if (!any(sources %in% c("company", "global_company", "security", "global_security", "crsp_names")))
    stop("Include at least one company, security, or crsp_names discovery source.")
  # Keep timeout changes local to this lookup; failed optional sources are reported.
  old_timeout <- DBI::dbGetQuery(con, "SHOW statement_timeout")[[1L]][1L]
  on.exit(DBI::dbGetQuery(con, "SELECT set_config('statement_timeout', $1, false)",
                         params = list(old_timeout)), add = TRUE)
  DBI::dbGetQuery(con, "SELECT set_config('statement_timeout', $1, false)",
                  params = list(as.character(as.integer(timeout_ms))))
  fetcher <- .wrds_fetcher(max_rows)
  fetch <- fetcher$fetch
  found <- .wrds_company_search(con, query, fetch, as_of, gvkey, fuzzy, sources, max_rows)
  discovery <- found$discovery
  ranked <- found$ranked
  candidates <- utils::head(ranked, as.integer(max_candidates))
  fetcher$add("candidate selection", if (nrow(ranked) > max_candidates) "limited" else "ok", nrow(candidates),
    paste(nrow(ranked), "distinct discovered candidates; max_candidates =", max_candidates))
  all_links <- list(); identifiers <- list()
  for (i in seq_len(nrow(candidates))) {
    candidate <- candidates[i, ]
    id <- candidate$candidate_id[[1L]]
    keys <- stats::na.omit(candidate$gvkey)
    permnos <- stats::na.omit(candidate$permno)
    label <- paste0(id, ":ccm")
    ccm <- fetch(label, function() wrds_link_ccm_history(con, keys, permnos, as_of, max_rows))
    all_links[[label]] <- ccm
    if (nrow(ccm)) identifiers[[label]] <- .wrds_id_evidence(ccm, registry$ccm, id)
    # LC/LU/LS are traversable links. Keep all other records in the raw output.
    bridges <- if (nrow(ccm)) ccm[ccm$linktype %in% c("LC", "LU", "LS") &
      !is.na(ccm$lpermno) & ccm$lpermno > 0, , drop = FALSE] else data.frame()
    if (nrow(bridges)) permnos <- unique(c(permnos, bridges$lpermno))
    # A name-only CRSP candidate may obtain a GVKEY through the CCM link.
    if (!length(keys) && nrow(bridges)) keys <- unique(bridges$gvkey)
    for (name in setdiff(sources, "ccm")) {
      spec <- registry[[name]]
      values <- if (spec$key == "gvkey") keys else permnos
      label <- paste0(id, ":", name)
      if (!length(values)) {
        fetcher$add(label, "skipped: no linking key")
        next
      }
      x <- fetch(label, function() {
        if (name == "ibes") wrds_link_ibes_history(con, values, as_of, max_rows) else
          .wrds_id_fetch(con, spec$schema, spec$table,
            where = .wrds_id_values(con, spec$key, values), as_of = as_of,
            start = spec$start, end = spec$end, limit = max_rows + 1L)
      })
      all_links[[label]] <- x
      if (!nrow(x)) next
      if (is.na(candidates$company_name[[i]]) && "conm" %in% names(x)) candidates$company_name[[i]] <- x$conm[[1L]]
      # Headers/security masters and BoardEx have no valid-from/to interval.
      # Do not pretend they establish historical identity at as_of.
      bridge <- if (spec$key == "permno" && !is.na(candidate$gvkey[[1L]])) bridges else NULL
      identifiers[[label]] <- .wrds_id_evidence(x, spec, id, bridge)
    }
  }
  result <- list(query = query, as_of = as_of, candidates = candidates,
    identifiers = dplyr::distinct(dplyr::bind_rows(c(list(.wrds_id_empty()), identifiers))),
    links = all_links, discovery = discovery, diagnostics = fetcher$log(),
    retrieved_at_utc = format(Sys.time(), tz = "UTC", usetz = TRUE))
  class(result) <- "wrds_identifiers"
  result
}

print.wrds_identifiers <- function(x, ...) {
  cat("Company identifier search:", x$query, "\n")
  if (!is.null(x$as_of)) {
    cat("Dated links restricted to:", as.character(x$as_of), "\n")
    cat("Undated/current records are included but are not historically validated.\n")
  }
  print(x$candidates)
  if (nrow(x$candidates) && nrow(x$identifiers)) {
    top <- x$candidates$candidate_id[[1L]]
    ids <- unique(x$identifiers[x$identifiers$candidate_id == top, c("identifier_type", "identifier")])
    summary <- ids |>
      dplyr::group_by(identifier_type) |>
      dplyr::summarise(values = paste(utils::head(unique(identifier), 5L), collapse = ", "),
                       n_values = dplyr::n_distinct(identifier), .groups = "drop")
    cat("\nTop candidate:", top, "(up to five values per type; review evidence before use)\n")
    print(summary, n = Inf, width = Inf)
  }
  cat("\n", nrow(x$identifiers), " identifier evidence rows; inspect $identifiers and $links.\n", sep = "")
  if (nrow(x$diagnostics)) {
    problems <- x$diagnostics[!x$diagnostics$status %in% c("ok", "no matches", "skipped: no linking key"), ]
    if (nrow(problems)) {
      cat("\nIncomplete sources (see $diagnostics):\n")
      print(problems)
    }
  }
  cat("Candidates remain separate; scores rank search matches, not identity probabilities.\n")
  invisible(x)
}
