# Exact lookups using the same source registry as get_identifiers().
get_links <- function(id1, date, id_type = "auto", to = "all", include_undated = TRUE,
                      con = wrds_start(reference = FALSE)) {
  registry <- .wrds_id_registry()
  registry$crsp_names$ids <- c(registry$crsp_names$ids,
                              cusip6 = "cusip", cusip9 = "cusip9")
  seed_types <- setdiff(unique(unlist(lapply(registry, function(s) names(s$ids)))),
                        c("compustat_iid", "ccm_liid"))
  seed_types <- setdiff(seed_types, "cusip")
  auto_types <- c("gvkey", "permno", "permco", "cik", "cusip6", "cusip8", "cusip9",
                  "isin", "ticker")
  id_type <- match.arg(id_type, c("auto", seed_types))
  to_types <- unique(unlist(lapply(registry, function(s) names(s$ids))))
  if (!identical(to, "all") && (!length(to) || any(!to %in% to_types))) {
    stop("Use to = 'all' or specify output identifier types.", call. = FALSE)
  }
  if (!length(id1) || !length(date) || !(length(date) %in% c(1L, length(id1)))) {
    stop("Supply a vector of IDs and one date or one date per ID.", call. = FALSE)
  }
  dates <- rep(as.Date(date), length.out = length(id1))
  ids <- toupper(trimws(as.character(id1)))
  inputs <- tibble::tibble(input_index = seq_along(ids), input_id = as.character(id1),
                          date = dates)
  evidence <- list()
  diagnostics <- list()
  valid <- which(!is.na(ids) & nzchar(ids) & !is.na(dates))

  normalize <- function(value, type) {
    if (type == "cusip6") return(substr(value, 1L, 6L))
    if (type %in% c("gvkey", "cik", "permno", "permco")) {
      return(sub("^0+(?=[0-9])", "", value, perl = TRUE))
    }
    value
  }
  shape <- c(gvkey = "^[0-9]{1,6}$", permno = "^[0-9]{1,9}$",
             permco = "^[0-9]{1,9}$", cik = "^[0-9]{1,10}$",
             cusip6 = "^[A-Z0-9*@#]{6}$", cusip8 = "^[A-Z0-9*@#]{8}$",
             cusip9 = "^[A-Z0-9*@#]{8}[0-9]$", isin = "^[A-Z]{2}[A-Z0-9]{9}[0-9]$",
             ticker = "^[A-Z0-9.-]{1,8}$", boardex_companyid = "^[0-9]{1,10}$",
             capital_iq_companyid = "^[0-9]{1,9}$", optionmetrics_secid = "^[0-9]{1,9}$")

  for (day in unique(as.character(dates[valid]))) {
    indices <- valid[as.character(dates[valid]) == day]
    query_types <- if (id_type == "auto") auto_types else id_type
    fetch <- function(spec, predicates, stage) {
      if (!length(predicates)) return(data.frame())
      tryCatch(.wrds_id_fetch(con, spec$schema, spec$table,
        where = paste(predicates, collapse = " OR "), as_of = day,
        start = spec$start, end = spec$end), error = function(e) {
          diagnostics[[length(diagnostics) + 1L]] <<- tibble::tibble(
            date = as.Date(day), source = paste(spec$schema, spec$table, sep = "."),
            stage = stage, detail = conditionMessage(e))
          data.frame()
        })
    }
    seeds <- list()
    for (name in names(registry)) {
      spec <- registry[[name]]
      if (!include_undated && is.null(spec$start)) next
      match_types <- intersect(query_types, names(spec$ids))
      matches <- lapply(match_types, function(type) {
        idx <- indices
        if (type %in% names(shape)) idx <- idx[grepl(shape[[type]], ids[idx])]
        idx
      })
      names(matches) <- match_types
      matches <- Filter(length, matches)
      predicates <- vapply(names(matches), function(type) {
        values <- normalize(ids[matches[[type]]], type)
        field <- as.character(DBI::dbQuoteIdentifier(con, spec$ids[[type]]))
        if (type == "cusip6") field <- paste0("left(", field, ", 6)")
        if (type == "gvkey") values <- sprintf("%06d", as.integer(values))
        if (type == "cik") {
          # Compustat may store the CIK with or without zero padding.
          field <- paste0("ltrim(", field, ", '0')")
        }
        paste0(field, " IN (", paste(DBI::dbQuoteString(con, unique(values)), collapse = ", "), ")")
      }, character(1))
      rows <- fetch(spec, predicates, "input")
      if (!nrow(rows)) next
      for (type in names(matches)) {
        field <- spec$ids[[type]]
        value <- normalize(toupper(trimws(as.character(rows[[field]]))), type)
        for (i in matches[[type]]) {
          hit <- rows[which(value == normalize(ids[i], type)), , drop = FALSE]
          if (name == "ccm") hit <- .wrds_links_valid_ccm(hit)
          if (!nrow(hit)) next
          seeds[[length(seeds) + 1L]] <- list(index = i, type = type, spec = spec, rows = hit)
        }
      }
    }
    if (!length(seeds)) next

    keys <- function(rows, field) {
      value <- rows[[field]]
      unique(value[!is.na(value) & nzchar(as.character(value))])
    }
    get_seed_key <- function(seed, type) {
      field <- seed$spec$ids[type]
      if (is.na(field)) return(character())
      value <- keys(seed$rows, field)
      if (type == "permno") value <- value[as.numeric(value) > 0]
      as.character(value)
    }
    gvkeys <- lapply(seeds, get_seed_key, "gvkey")
    permnos <- lapply(seeds, get_seed_key, "permno")
    ccm <- registry$ccm
    bridge_rows <- .wrds_links_valid_ccm(fetch(ccm, c(
      .wrds_id_values(con, "gvkey", unlist(gvkeys)),
      .wrds_id_values(con, "lpermno", unlist(permnos))), "bridge"))
    bridges <- lapply(seq_along(seeds), function(j) {
      if (!nrow(bridge_rows)) return(bridge_rows)
      keep <- if (length(gvkeys[[j]])) bridge_rows$gvkey %in% gvkeys[[j]] else
        as.character(bridge_rows$lpermno) %in% permnos[[j]]
      bridge_rows[keep, , drop = FALSE]
    })
    gvkeys <- Map(function(keys0, rows) unique(c(keys0, keys(rows, "gvkey"))), gvkeys, bridges)
    permnos <- Map(function(keys0, rows) unique(c(keys0, keys(rows, "lpermno"))), permnos, bridges)

    add_evidence <- function(rows, spec, j, stage) {
      if (!nrow(rows)) return(invisible(NULL))
      seed <- seeds[[j]]
      if ("cusip6" %in% names(spec$ids)) {
        rows$.cusip6 <- substr(rows[[spec$ids[["cusip6"]]]], 1L, 6L)
        spec$ids["cusip6"] <- ".cusip6"
      }
      found <- .wrds_id_evidence(rows, spec, as.character(seed$index))
      if (!nrow(found)) return(invisible(NULL))
      found$input_index <- seed$index
      found$input_type <- seed$type
      found$seed_source <- paste(seed$spec$schema, seed$spec$table, sep = ".")
      found$match_path <- switch(stage, input = found$seed_source,
        bridge = paste(found$seed_source, found$source, sep = " -> "),
        expand = paste(found$seed_source, "via GVKEY/PERMNO", found$source, sep = " -> "))
      found$dated_path <- !is.null(seed$spec$start) && !is.null(spec$start)
      # Bounds are from the output source. The seed and bridge were separately
      # required to be valid on the request date when their tables have dates.
      evidence[[length(evidence) + 1L]] <<- dplyr::select(found, -candidate_id)
    }
    for (j in seq_along(seeds)) {
      add_evidence(seeds[[j]]$rows, seeds[[j]]$spec, j, "input")
      add_evidence(bridges[[j]], ccm, j, "bridge")
    }
    for (name in setdiff(names(registry), "ccm")) {
      spec <- registry[[name]]
      if (!include_undated && is.null(spec$start)) next
      values <- if (spec$key == "gvkey") gvkeys else permnos
      if (!length(unlist(values))) next
      rows <- fetch(spec, .wrds_id_values(con, spec$key, unlist(values)), "expand")
      if (!nrow(rows)) next
      for (j in seq_along(seeds)) {
        add_evidence(rows[as.character(rows[[spec$key]]) %in% values[[j]], , drop = FALSE],
                     spec, j, "expand")
      }
    }
  }
  details <- dplyr::bind_rows(evidence)
  if (!nrow(details)) {
    details <- dplyr::select(.wrds_id_empty(), -candidate_id)
    details$input_index <- integer()
    details$input_type <- character()
    details$seed_source <- character()
    details$dated_path <- logical()
  }
  matched <- unique(details$input_index)
  if (!identical(to, "all")) details <- details[details$identifier_type %in% to, ]
  links <- details |>
    dplyr::distinct(input_index, input_type, identifier_type, identifier) |>
    dplyr::inner_join(inputs, by = "input_index") |>
    dplyr::select(input_index, input_id, date, input_type, identifier_type, identifier) |>
    dplyr::arrange(input_index, input_type, identifier_type, identifier)
  inputs$status <- "invalid or missing ID/date"
  inputs$status[valid] <- "no exact match"
  inputs$status[matched] <- "matched"
  attr(links, "coverage") <- inputs
  attr(links, "evidence") <- dplyr::distinct(details)
  attr(links, "diagnostics") <- dplyr::bind_rows(diagnostics)
  if (length(diagnostics)) warning("Some WRDS queries failed. See attr(result, 'diagnostics').", call. = FALSE)
  links
}

.wrds_links_valid_ccm <- function(rows) {
  if (!nrow(rows)) return(rows)
  rows[which(rows$linktype %in% c("LC", "LU", "LS") & rows$lpermno > 0), , drop = FALSE]
}
