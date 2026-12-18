# Look up reported S34 positions using a reporting quarter and a vector of IDs.
get_owners <- function(date, id_type = "auto", ids, con = wrds_start(reference = FALSE),
                       vintage = c("first", "latest")) {
  types <- c("auto", "cusip6", "cusip8", "cusip9", "permno", "gvkey")
  if (missing(ids)) {
    ids <- id_type
    id_type <- "auto"
  } else {
    type_expr <- substitute(id_type)
    if (is.symbol(type_expr) && as.character(type_expr) %in% types) {
      id_type <- as.character(type_expr)
    }
    id_type <- match.arg(id_type, types)
  }
  vintage <- match.arg(vintage)
  if (!length(ids) || !length(date)) stop("Supply at least one ID and date.", call. = FALSE)
  if (length(date) != 1L && length(date) != length(ids)) {
    stop("Supply one date for all IDs, or one date per ID.", call. = FALSE)
  }
  date <- rep(as.Date(date), length.out = length(ids))
  ids <- as.character(ids)
  key <- toupper(trimws(ids))
  key <- gsub("[[:space:]-]", "", key)
  type <- rep(id_type, length(key))
  if (id_type == "auto") type <- paste0("cusip", nchar(key))
  valid <- !is.na(date) & !is.na(key) & (
    (type == "cusip6" & grepl("^[A-Z0-9*@#]{6}$", key)) |
    (type == "cusip8" & grepl("^[A-Z0-9*@#]{8}$", key)) |
    (type == "cusip9" & grepl("^[A-Z0-9*@#]{8}[0-9]$", key)) |
    (type == "permno" & grepl("^[0-9]{1,9}$", key)) |
    (type == "gvkey" & grepl("^[0-9]{1,6}$", key))
  )
  key[valid & type == "cusip9"] <- substr(key[valid & type == "cusip9"], 1L, 8L)
  gvkeys <- which(valid & type == "gvkey")
  key[gvkeys] <- sprintf("%06d", as.integer(key[gvkeys]))
  permnos <- which(valid & type == "permno")
  key[permnos] <- as.character(as.integer(key[permnos]))

  # Subtract one day from the quarter start unless the input is a quarter end.
  report_date <- .wrds_owner_quarter(date)

  requests <- tibble::tibble(input_index = seq_along(ids), input_id = ids,
    id_type = type, requested_date = date, report_date = as.Date(report_date))
  requests$status <- ifelse(valid, "no reported positions", "invalid or missing ID/date")
  positions <- tibble::tibble(input_index = integer(), cusip8 = character(),
    manager_number = numeric(), manager_name = character(), file_date = as.Date(character()),
    shares = numeric(), sole = numeric(), shared = numeric(), no = numeric(),
    holding_type = numeric(), matched_permno = character())

  if (any(valid)) {
    quarters <- unique(report_date[valid])
    coverage <- DBI::dbGetQuery(con, glue::glue_sql(
      "SELECT rdate, count(DISTINCT mgrno)::integer AS reporting_managers
       FROM tr_13f.s34type1 WHERE rdate IN ({quarters*})
         AND fdate IS NOT NULL GROUP BY rdate", .con = con))
    covered <- report_date %in% coverage$rdate
    requests$status[valid & !covered] <- "quarter unavailable in S34"
    lookup <- unique(data.frame(report_date = report_date[valid & covered],
      id_type = type[valid & covered], key = key[valid & covered]))
    lookup$lookup_id <- seq_len(nrow(lookup))
    batches <- unlist(lapply(split(seq_len(nrow(lookup)), lookup$id_type == "cusip6"),
      function(idx) split(idx, ceiling(seq_along(idx) / 250))), recursive = FALSE)
    rows <- dplyr::bind_rows(lapply(batches, function(idx) {
      .wrds_owners_query(con, lookup[idx, , drop = FALSE], vintage)
    }))
    if (nrow(rows)) {
      input_keys <- tibble::tibble(input_index = requests$input_index[valid & covered],
        report_date = report_date[valid & covered], id_type = type[valid & covered],
        key = key[valid & covered])
      map <- dplyr::inner_join(input_keys, lookup, by = c("report_date", "id_type", "key"))
      positions <- rows |>
        dplyr::inner_join(map[c("input_index", "lookup_id")], by = "lookup_id",
                          relationship = "many-to-many") |>
        dplyr::select(-lookup_id)
      requests$status[requests$input_index %in% positions$input_index] <- "matched"
    }
  }
  result <- dplyr::inner_join(requests, positions, by = "input_index", relationship = "one-to-many") |>
    dplyr::select(-status) |>
    dplyr::arrange(input_index, manager_name, manager_number, cusip8)
  attr(result, "coverage") <- requests
  attr(result, "source") <- "tr_13f.s34type1 / tr_13f.s34type3"
  attr(result, "vintage") <- vintage
  unavailable <- unique(requests$report_date[requests$status == "quarter unavailable in S34"])
  if (length(unavailable)) warning("No S34 reports for ", paste(unavailable, collapse = ", "), ".", call. = FALSE)
  covered_quarters <- requests$report_date[requests$status %in% c("matched", "no reported positions")]
  if (any(valid)) .wrds_warn_missing_owners(con, covered_quarters, vintage)
  result
}

.wrds_owners_query <- function(con, lookup, vintage) {
  values <- glue::glue_sql("({lookup$lookup_id}::integer, {lookup$report_date}::date,
                           {lookup$id_type}::text, {lookup$key}::text)", .con = con)
  values <- DBI::SQL(paste(values, collapse = ", "))
  dates <- unique(lookup$report_date)
  direction <- DBI::SQL(if (vintage == "first") "ASC" else "DESC")
  holding_key <- DBI::SQL(if (all(lookup$id_type == "cusip6")) "left(h.cusip, 6)" else "h.cusip")
  linked <- DBI::SQL(if (any(lookup$id_type %in% c("permno", "gvkey"))) "
        UNION ALL
        SELECT lookup_id, rdate, cusip, permno
        FROM (
          SELECT i.lookup_id, i.rdate, n.cusip, n.permno
          FROM input i JOIN crsp.stocknames_v2 n
            ON n.permno = CASE WHEN i.id_type = 'permno' THEN i.id::integer END
            AND i.rdate BETWEEN n.namedt AND COALESCE(n.nameenddt, 'infinity'::date)
          UNION
          SELECT i.lookup_id, i.rdate, n.cusip, n.permno
          FROM input i JOIN crsp.ccmxpf_lnkhist c
            ON i.id_type = 'gvkey' AND c.gvkey = i.id AND c.linktype IN ('LC', 'LU', 'LS')
            AND i.rdate BETWEEN COALESCE(c.linkdt, '-infinity'::date)
                            AND COALESCE(c.linkenddt, 'infinity'::date)
          JOIN crsp.stocknames_v2 n ON n.permno = c.lpermno
            AND i.rdate BETWEEN n.namedt AND COALESCE(n.nameenddt, 'infinity'::date)
        ) linked WHERE char_length(cusip) = 8" else "")
  DBI::dbGetQuery(con, glue::glue_sql(
    "WITH input(lookup_id, rdate, id_type, id) AS (VALUES {values}),
      targets AS (
        SELECT lookup_id, rdate, id AS cusip, NULL::integer AS permno
        FROM input WHERE id_type IN ('cusip6', 'cusip8', 'cusip9')
        {linked}
      ),
      managers AS (
        SELECT DISTINCT ON (rdate, mgrno) rdate, mgrno, mgrname, fdate
        FROM tr_13f.s34type1 WHERE rdate IN ({dates*}) AND fdate IS NOT NULL
        ORDER BY rdate, mgrno, fdate {direction}, mgrname NULLS LAST
      )
      SELECT t.lookup_id, h.cusip AS cusip8, m.mgrno AS manager_number,
             m.mgrname AS manager_name, m.fdate AS file_date,
             h.shares, h.sole, h.shared, h.no, h.type AS holding_type,
             t.permno::text AS matched_permno
      FROM managers m
      JOIN tr_13f.s34type3 h ON h.mgrno = m.mgrno AND h.fdate = m.fdate
      JOIN targets t ON t.rdate = m.rdate AND {holding_key} = t.cusip
      WHERE h.shares > 0", .con = con))
}
