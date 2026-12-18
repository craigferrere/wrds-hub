# WRDS institutional-ownership helpers ------------------------------------


#' Pull Thomson 13F holdings for selected filing dates
#'
#' @param wrds Active WRDS DBI connection.
#' @param filing_dates Filing dates from TFN s34type1.
#' @param chunk_size Number of filing dates per query.
#' @param positive_shares Whether to retain only strictly positive holdings.
#'
#' @return A data frame from tfn.s34type3.

#' Normalize CUSIPs for matching
#'
#' Removes spaces and punctuation, converts to uppercase, and retains the
#' first eight characters used by CRSP NCUSIP and Thomson 13F.
normalize_cusip8 <- function(x) {
  x <- toupper(
    gsub(
      "[^A-Z0-9]",
      "",
      trimws(as.character(x))
    )
  )
  
  x[x == ""] <- NA_character_
  
  substr(x, 1L, 8L)
}

# Which CRSP files to use. "new" is CRSP's current format, updated quarterly.
# "old" is the retired format (crsp.msf, crsp.msenames), which ends on 2024-12-31.
# To rerun an older project exactly: options(wrds.crsp = "old")
.crsp_version <- function(crsp) {
  if (!is.character(crsp) || length(crsp) != 1L || !crsp %in% c("new", "old")) {
    stop("crsp must be \"new\" or \"old\".", call. = FALSE)
  }
  crsp
}

.crsp_schema <- function() {
  schema <- getOption("wrds.crsp_stock", "crsp_q_stock")
  if (!grepl("^[A-Za-z_][A-Za-z0-9_]*$", schema)) stop("wrds.crsp_stock must be a schema name.", call. = FALSE)
  DBI::SQL(schema)
}

# Say so instead of quietly returning a short sample.
.warn_crsp_end <- function(wrds, end_date, crsp) {
  if (crsp == "old") {
    last <- as.Date("2024-12-31")
  } else {
    last <- as.Date(DBI::dbGetQuery(wrds, glue::glue_sql("SELECT max(mthcaldt) AS last FROM {.crsp_schema()}.msf_v2", .con = wrds))$last)
  }
  if (isTRUE(any(as.Date(end_date) > last))) {
    warning("CRSP's ", crsp, " files end on ", last, ". Later dates will be missing.", call. = FALSE)
  }
}

# Old two-digit share code from the current CRSP fields.
.crsp_share_code_sql <- "
  CASE
    WHEN securitytype = 'FUND' AND securitysubtype = 'ETF' THEN CASE WHEN usincflg = 'N' THEN 75 ELSE 73 END
    WHEN securitytype = 'FUND' AND securitysubtype = 'CEF' THEN
      CASE WHEN sharetype = 'SB' THEN 44 WHEN sharetype = 'UG' THEN 74
           WHEN sharetype = 'NS' AND usincflg = 'N' THEN 15 WHEN sharetype = 'NS' THEN 14 END
    WHEN securitytype = 'EQTY' AND securitysubtype = 'COM' THEN
      CASE sharetype
        WHEN 'NS' THEN CASE WHEN issuertype = 'REIT' THEN 18 WHEN usincflg = 'N' THEN 12 WHEN usincflg = 'Y' AND issuertype = 'ACOR' THEN 10 WHEN usincflg = 'Y' THEN 11 END
        WHEN 'AD' THEN CASE WHEN issuertype = 'ACOR' THEN 30 ELSE 31 END
        WHEN 'SB' THEN CASE WHEN issuertype = 'REIT' THEN 48 ELSE 41 END
        WHEN 'UG' THEN CASE WHEN usincflg = 'N' THEN 72 WHEN issuertype = 'ACOR' THEN 70 ELSE 71 END
        WHEN 'CE' THEN 21
      END
  END"

#' Pull CRSP monthly stock observations for selected PERMNOs
#'
#' Columns keep their old names. prc is negative for a bid-ask average.
#' With crsp = "new", ret includes the delisting return, and the delisting
#' month has no price or split factors unless the stock traded at month-end.
#'
#' @param crsp "new" (default) or "old"; see .crsp_version above.
pull_crsp_monthly_stock <- function(wrds, permnos, begin_date, end_date, permno_chunk_size = 2000L,
                                    crsp = getOption("wrds.crsp", "new")) {
  crsp <- .crsp_version(crsp)
  permnos <- sort(unique(as.integer(permnos)))
  permnos <- permnos[!is.na(permnos)]

  if (length(permnos) == 0L) {
    return(tibble::tibble(permno = integer(), date = as.Date(character()), prc = numeric(), ret = numeric(), shrout = numeric(), cfacpr = numeric(), cfacshr = numeric()))
  }
  .warn_crsp_end(wrds, end_date, crsp)
  begin_date <- as.Date(begin_date)
  end_date <- as.Date(end_date)

  select <- if (crsp == "old") {
    "SELECT permno, date, prc, ret, shrout, cfacpr, cfacshr FROM crsp.msf
     WHERE permno IN ({chunk*}) AND date BETWEEN {begin_date} AND {end_date}"
  } else {
    "SELECT permno, mthcaldt AS date,
       CASE WHEN mthdelflg <> 'N' AND mthprcdt < mthcaldt THEN NULL
            WHEN mthprcflg = 'BA' THEN -mthprc ELSE mthprc END AS prc,
       mthret AS ret, shrout,
       CASE WHEN mthdelflg = 'N' OR mthprcdt = mthcaldt THEN mthcumfacpr END AS cfacpr,
       CASE WHEN mthdelflg = 'N' OR mthprcdt = mthcaldt THEN mthcumfacshr END AS cfacshr
     FROM {schema}.msf_v2
     WHERE permno IN ({chunk*}) AND mthcaldt BETWEEN {begin_date} AND {end_date}"
  }
  schema <- .crsp_schema()
  chunks <- split(permnos, ceiling(seq_along(permnos) / permno_chunk_size))
  lapply(chunks, function(chunk) DBI::dbGetQuery(wrds, glue::glue_sql(select, .con = wrds))) |>
    dplyr::bind_rows() |> tibble::as_tibble() |>
    dplyr::mutate(permno = as.integer(permno), date = as.Date(date), dplyr::across(c(prc, ret, shrout, cfacpr, cfacshr), as.numeric)) |>
    dplyr::arrange(permno, date)
}

# Pull and prepare first Thomson 13F manager filing vintages
pull_tfn_manager_vintages <- function(wrds, begin_date, end_date, reporting_gap_days = 100L) {
  dplyr::tbl(wrds, dbplyr::in_schema("tfn", "s34type1")) |>
    dplyr::filter(rdate >= as.Date(begin_date), rdate <= as.Date(end_date)) |>
    dplyr::select(rdate, fdate, mgrno, mgrname) |>
    dplyr::collect() |> dplyr::mutate(rdate = as.Date(rdate), fdate = as.Date(fdate), mgrno = as.integer(mgrno)) |>
    keep_first_vintage(id_col = "mgrno", report_date_col = "rdate", vintage_date_col = "fdate") |>
    mark_reporting_spells(id_col = "mgrno", date_col = "rdate", max_gap_days = reporting_gap_days) |>
    dplyr::add_count(rdate, name = "NumInst")
}

#' Pull first-vintage Thomson 13F holdings for selected CUSIPs
#'
#' Selects the earliest filing vintage for each manager-report date on WRDS,
#' then returns only holdings for the requested CUSIPs.
pull_tfn_first_vintage_holdings <- function(
    wrds,
    report_dates,
    cusips,
    report_date_chunk_size = 8L,
    cusip_chunk_size = 500L,
    positive_shares = TRUE,
    output_dir = NULL,
    overwrite = FALSE
) {
  report_dates <- sort(
    unique(
      as.Date(report_dates)
    )
  )
  
  report_dates <- report_dates[
    !is.na(report_dates)
  ]
  
  cusips <- sort(
    unique(
      normalize_cusip8(cusips)
    )
  )
  
  cusips <- cusips[
    !is.na(cusips)
  ]
  
  if (
    length(report_dates) == 0L ||
    length(cusips) == 0L
  ) {
    return(tibble::tibble())
  }
  
  date_chunks <- split(
    report_dates,
    ceiling(
      seq_along(report_dates) /
        report_date_chunk_size
    )
  )
  
  cusip_chunks <- split(
    cusips,
    ceiling(
      seq_along(cusips) /
        cusip_chunk_size
    )
  )
  
  if (!is.null(output_dir)) {
    dir.create(
      output_dir,
      recursive = TRUE,
      showWarnings = FALSE
    )
    
    if (!requireNamespace("arrow", quietly = TRUE)) {
      stop(
        "Package 'arrow' is required when output_dir is supplied.",
        call. = FALSE
      )
    }
  }
  
  total_queries <-
    length(date_chunks) *
    length(cusip_chunks)
  
  result_list <- if (is.null(output_dir)) {
    vector("list", total_queries)
  } else {
    NULL
  }
  
  output_files <- character()
  query_index <- 0L
  
  share_condition <- if (isTRUE(positive_shares)) {
    DBI::SQL("AND h.shares > 0")
  } else {
    DBI::SQL("")
  }
  
  for (date_i in seq_along(date_chunks)) {
    for (cusip_i in seq_along(cusip_chunks)) {
      query_index <- query_index + 1L
      
      message(
        "Pulling first-vintage holdings chunk ",
        query_index,
        " of ",
        total_queries
      )
      
      output_file <- if (!is.null(output_dir)) {
        file.path(
          output_dir,
          sprintf(
            "holdings_%04d.parquet",
            query_index
          )
        )
      } else {
        NULL
      }
      
      if (
        !is.null(output_file) &&
        file.exists(output_file) &&
        !isTRUE(overwrite)
      ) {
        message("Skipping existing file: ", output_file)
        output_files <- c(
          output_files,
          output_file
        )
        next
      }
      
      query <- glue::glue_sql(
        "
        WITH first_vintages AS (
          SELECT DISTINCT ON (rdate, mgrno)
            rdate,
            fdate,
            mgrno
          FROM tfn.s34type1
          WHERE rdate IN ({report_dates*})
          ORDER BY rdate, mgrno, fdate
        )
        SELECT
          v.rdate,
          v.fdate,
          h.mgrno,
          h.cusip,
          h.shares
        FROM first_vintages AS v
        INNER JOIN tfn.s34type3 AS h
          ON v.fdate = h.fdate
         AND v.mgrno = h.mgrno
        WHERE h.cusip IN ({cusips*})
          {share_condition}
        ",
        report_dates = date_chunks[[date_i]],
        cusips = cusip_chunks[[cusip_i]],
        share_condition = share_condition,
        .con = wrds
      )
      
      chunk <- DBI::dbGetQuery(
        wrds,
        query
      ) |>
        dplyr::mutate(
          rdate = as.Date(rdate),
          fdate = as.Date(fdate),
          mgrno = as.integer(mgrno),
          cusip = normalize_cusip8(cusip),
          shares = as.numeric(shares)
        )
      
      if (is.null(output_dir)) {
        result_list[[query_index]] <- chunk
      } else {
        arrow::write_parquet(
          chunk,
          output_file,
          compression = "zstd"
        )
        
        output_files <- c(
          output_files,
          output_file
        )
      }
      
      rm(chunk)
      gc()
    }
  }
  
  # Warn if a large owner has no holdings at all in a quarter (needs the hub).
  if (exists(".wrds_warn_missing_owners", mode = "function")) {
    .wrds_warn_missing_owners(wrds, report_dates)
  }

  if (is.null(output_dir)) {
    return(
      dplyr::bind_rows(result_list)
    )
  }
  
  tibble::tibble(
    file = output_files
  )
}

#' Pull CRSP security-name history for selected PERMNOs
#'
#' @param wrds Active WRDS DBI connection.
#' @param permnos Vector of CRSP PERMNOs.
#' @param begin_date Beginning of relevant date interval.
#' @param end_date End of relevant date interval.
#' @param share_codes Optional CRSP share codes to retain.
#'
#' @param crsp "new" (default) or "old" CRSP files.
#'
#' @return CRSP name records overlapping the specified period.
pull_crsp_name_history <- function(
    wrds,
    permnos,
    begin_date,
    end_date,
    share_codes = c(10L, 11L),
    crsp = getOption("wrds.crsp", "new")
) {
  crsp <- .crsp_version(crsp)
  permnos <- sort(unique(as.integer(permnos)))
  permnos <- permnos[!is.na(permnos)]

  if (length(permnos) == 0L) {
    return(tibble::tibble(
      permno = integer(),
      ncusip = character(),
      shrcd = integer(),
      namedt = as.Date(character()),
      nameendt = as.Date(character())
    ))
  }

  .warn_crsp_end(wrds, end_date, crsp)

  # share_codes = NULL means "don't restrict by share class at all". The
  # default c(10L, 11L) (plain common stock) silently drops entities CRSP
  # codes differently -- REITs (18), LP/MLP units (71), foreign-domiciled
  # common (12), closed-end funds (44), etc. -- which matters for a
  # hand-picked case list that isn't limited to ordinary common stock.
  shrcd_clause <- if (is.null(share_codes)) {
    DBI::SQL("")
  } else {
    glue::glue_sql("AND shrcd IN ({share_codes*})", share_codes = share_codes, .con = wrds)
  }

  names_source <- if (crsp == "old") {
    DBI::SQL("SELECT permno, ncusip, shrcd, namedt, nameendt FROM crsp.msenames")
  } else {
    DBI::SQL(paste0("SELECT permno, cusip AS ncusip, ", .crsp_share_code_sql,
      " AS shrcd, namedt, nameenddt AS nameendt FROM ", .crsp_schema(), ".stocknames_v2"))
  }

  query <- glue::glue_sql(
    "
    SELECT permno, ncusip, shrcd, namedt, nameendt
    FROM ({names_source}) AS n
    WHERE permno IN ({permnos*})
      {shrcd_clause}
      AND NOT (
        COALESCE(nameendt, DATE '9999-12-31') < {begin_date}
        OR namedt > {end_date}
      )
    ",
    names_source = names_source,
    permnos = permnos,
    shrcd_clause = shrcd_clause,
    begin_date = as.Date(begin_date),
    end_date = as.Date(end_date),
    .con = wrds
  )

  DBI::dbGetQuery(wrds, query) |>
    dplyr::mutate(
      permno = as.integer(permno),
      ncusip = trimws(as.character(ncusip)),
      shrcd = as.integer(shrcd),
      namedt = as.Date(namedt),
      nameendt = as.Date(nameendt)
    )
}


#' Map 13F CUSIPs to CRSP PERMNOs using security-name dates
#'
#' @param holdings Holdings containing cusip and rdate.
#' @param name_history CRSP name history.
#' @param report_date_col Holdings report-date column.
#'
#' @return Holdings mapped to valid CRSP PERMNOs.
map_holdings_to_permno <- function(
    holdings,
    name_history,
    report_date_col = "rdate"
) {
  required_holdings <- c(
    "cusip",
    report_date_col
  )
  
  required_names <- c(
    "permno",
    "ncusip",
    "namedt",
    "nameendt"
  )
  
  missing_holdings <- setdiff(
    required_holdings,
    names(holdings)
  )
  
  missing_names <- setdiff(
    required_names,
    names(name_history)
  )
  
  if (length(missing_holdings) > 0L) {
    stop(
      "Holdings missing columns: ",
      paste(missing_holdings, collapse = ", "),
      call. = FALSE
    )
  }
  
  if (length(missing_names) > 0L) {
    stop(
      "Name history missing columns: ",
      paste(missing_names, collapse = ", "),
      call. = FALSE
    )
  }
  
  holdings_prepared <- holdings |>
    dplyr::mutate(
      cusip = normalize_cusip8(cusip),
      ._report_date =
        as.Date(.data[[report_date_col]])
    )
  
  names_prepared <- name_history |>
    dplyr::transmute(
      permno = as.integer(permno),
      ncusip = normalize_cusip8(ncusip),
      shrcd = as.integer(shrcd),
      namedt = as.Date(namedt),
      nameendt = as.Date(nameendt),
      ._nameendt_effective =
        dplyr::coalesce(
          as.Date(nameendt),
          as.Date("9999-12-31")
        )
    )
  
  holdings_prepared |>
    dplyr::inner_join(
      names_prepared,
      by = dplyr::join_by(
        cusip == ncusip,
        ._report_date >= namedt,
        ._report_date <= ._nameendt_effective
      ),
      relationship = "many-to-many"
    ) |>
    dplyr::filter(
      !is.na(permno)
    ) |>
    dplyr::select(
      -._report_date,
      -._nameendt_effective
    ) |>
    dplyr::distinct()
}

#' Add CRSP name-history fields to monthly stock observations
#'
#' @param monthly_stock CRSP monthly stock-file observations.
#' @param name_history CRSP name history.
#' @param share_codes CRSP share codes to retain.
#'
#' @return Monthly CRSP observations with valid name-history records.
build_crsp_monthly_security_panel <- function(
    monthly_stock,
    name_history,
    share_codes = c(10L, 11L)
) {
  monthly_prepared <- monthly_stock |>
    dplyr::mutate(
      permno = as.integer(permno),
      date = as.Date(date)
    )
  
  names_prepared <- name_history |>
    dplyr::transmute(
      permno = as.integer(permno),
      ncusip = normalize_cusip8(ncusip),
      shrcd = as.integer(shrcd),
      namedt = as.Date(namedt),
      nameendt = as.Date(nameendt),
      ._nameendt_effective =
        dplyr::coalesce(
          as.Date(nameendt),
          as.Date("9999-12-31")
        )
    )

  # share_codes = NULL means "don't restrict by share class" -- see
  # pull_crsp_name_history() for why (REITs/LP-MLP units/foreign-domiciled
  # common/closed-end funds carry share codes outside 10/11).
  if (!is.null(share_codes)) {
    names_prepared <- names_prepared |>
      dplyr::filter(
        shrcd %in% share_codes
      )
  }

  monthly_prepared |>
    dplyr::inner_join(
      names_prepared,
      by = dplyr::join_by(
        permno,
        date >= namedt,
        date <= ._nameendt_effective
      ),
      relationship = "many-to-many"
    ) |>
    dplyr::select(
      -._nameendt_effective
    ) |>
    dplyr::distinct()
}

#' Convert monthly CRSP observations to quarter-end security observations
#'
#' Adjusts price and shares using CRSP adjustment factors, calculates
#' market equity, and retains the latest monthly observation in each quarter.
prepare_crsp_quarterly <- function(monthly_stock, crsp = getOption("wrds.crsp", "new")) {
  crsp <- .crsp_version(crsp)
  required <- c(
    "permno", "date", "prc", "shrout",
    "cfacpr", "cfacshr", "ncusip"
  )

  missing <- setdiff(required, names(monthly_stock))

  if (length(missing) > 0L) {
    stop(
      "Monthly CRSP data missing columns: ",
      paste(missing, collapse = ", "),
      call. = FALSE
    )
  }

  monthly_stock |>
    dplyr::mutate(
      permno = as.integer(permno),
      date = as.Date(date),
      qdate = qend(date),

      # Split-adjusted price
      P = abs(as.numeric(prc)) / as.numeric(cfacpr),

      # Split-adjusted shares outstanding; CRSP shrout is in thousands
      TSO = as.numeric(shrout) *
        as.numeric(cfacshr) *
        1000,

      TSO = dplyr::if_else(
        TSO > 0,
        TSO,
        NA_real_
      ),

      # Market equity in millions, from the actual price and share count.
      # Price and share split factors sometimes differ, so P * TSO can be wrong.
      # crsp = "old" keeps the earlier formula for older projects.
      ME = if (crsp == "old") P * TSO / 1e6 else {
        me <- abs(as.numeric(prc)) * as.numeric(shrout) / 1000
        dplyr::if_else(me > 0 & !is.na(P) & !is.na(TSO), me, NA_real_)
      }
    ) |>
    dplyr::group_by(permno, qdate) |>
    dplyr::slice_max(
      order_by = date,
      n = 1L,
      with_ties = FALSE
    ) |>
    dplyr::ungroup() |>
    dplyr::select(
      permno,
      qdate,
      P,
      TSO,
      ME,
      cfacshr,
      ncusip
    )
}


#' Adjust TFN holdings shares using CRSP split factors
#'
#' Matches holdings report dates to CRSP quarter-end observations.
adjust_13f_shares <- function(
    holdings,
    crsp_quarterly
) {
  .ownership_require_columns(holdings, c("rdate", "mgrno", "permno", "shares"), "Holdings")
  .ownership_require_columns(crsp_quarterly, c("permno", "qdate", "cfacshr"), "CRSP quarterly data")

  holdings |>
    dplyr::mutate(
      rdate = as.Date(rdate),
      permno = as.integer(permno),
      shares = as.numeric(shares)
    ) |>
    dplyr::inner_join(
      crsp_quarterly |>
        dplyr::select(
          permno,
          qdate,
          cfacshr
        ),
      by = c(
        "permno",
        "rdate" = "qdate"
      ),
      relationship = "many-to-one"
    ) |>
    dplyr::mutate(
      shares_adj = shares * as.numeric(cfacshr)
    )
}


# Keep group keys aligned when combining raw holdings and intermediate chunks.
.ownership_manager_keys <- function(holdings) {
  c("permno", "rdate", "mgrno",
    intersect(c("NumInst", "First_Report", "Last_Report"), names(holdings)))
}

.ownership_require_columns <- function(data, required, label) {
  missing <- setdiff(required, names(data))
  if (length(missing)) {
    stop(label, " missing columns: ", paste(missing, collapse = ", "), call. = FALSE)
  }
}

#' Aggregate mapped 13F holdings to manager-security-quarter
#'
#' Multiple CUSIPs or source rows for the same manager and PERMNO are
#' combined into one adjusted shareholding.
aggregate_13f_holdings <- function(holdings) {
  .ownership_require_columns(holdings, c("permno", "rdate", "mgrno", "shares_adj"), "Holdings")
  group_cols <- .ownership_manager_keys(holdings)

  holdings_dt <- data.table::as.data.table(
    data.table::copy(holdings)
  )

  result <- holdings_dt[
    ,
    .(
      shares_adj = sum(shares_adj, na.rm = TRUE),
      n_source_rows = .N,
      n_cusips = if ("cusip" %in% names(holdings_dt)) {
        data.table::uniqueN(cusip)
      } else {
        .N
      }
    ),
    by = group_cols
  ]

  tibble::as_tibble(result)
}

#' Roll manager-level 13F holdings up to a firm-quarter panel
#'
#' Creates one observation per PERMNO-quarter using the CRSP quarterly
#' security panel as the firm-quarter universe.
#'
#' @param holdings Manager-security-quarter holdings containing permno,
#'   rdate, mgrno, and shares_adj.
#' @param crsp_quarterly CRSP firm-quarter panel containing permno, qdate,
#'   TSO, P, and ME.
#' @param ior_threshold Threshold used to flag unusually high institutional
#'   ownership ratios.
#'
#' @return A firm-quarter institutional-ownership panel.
build_io_firm_quarter_panel <- function(
    holdings,
    crsp_quarterly,
    ior_threshold = 1.20
) {
  .ownership_require_columns(holdings, c("permno", "rdate", "mgrno", "shares_adj"), "Holdings")
  .ownership_require_columns(crsp_quarterly, c("permno", "qdate", "TSO", "P", "ME"), "CRSP quarterly data")

  holdings_rollup <- holdings |>
    dplyr::group_by(permno, rdate) |>
    dplyr::summarise(
      n_institutions = dplyr::n_distinct(mgrno),
      total_shares_held = sum(shares_adj, na.rm = TRUE),
      IO_SS = sum(shares_adj^2, na.rm = TRUE),
      .groups = "drop"
    ) |>
    dplyr::mutate(
      IOC_HHI = dplyr::if_else(
        total_shares_held > 0,
        IO_SS / total_shares_held^2,
        NA_real_
      )
    ) |>
    dplyr::select(-IO_SS)

  crsp_quarterly |>
    dplyr::transmute(
      permno = as.integer(permno),
      rdate = as.Date(qdate),
      TSO = as.numeric(TSO),
      P = as.numeric(P),
      ME = as.numeric(ME)
    ) |>
    dplyr::left_join(
      holdings_rollup,
      by = c("permno", "rdate"),
      relationship = "one-to-one"
    ) |>
    dplyr::mutate(
      n_institutions = dplyr::coalesce(
        n_institutions,
        0L
      ),

      total_shares_held = dplyr::coalesce(
        total_shares_held,
        0
      ),

      IOR = dplyr::if_else(
        !is.na(TSO) & TSO > 0,
        total_shares_held / TSO,
        NA_real_
      ),

      IOR_above_threshold = (
        !is.na(IOR) &
          IOR > ior_threshold
      ),

      # No holdings appear in TFN for this firm-quarter
      IO_ZERO_REPORTED = (
        n_institutions == 0L
      ),

      # Ownership ratio cannot be calculated because TSO is unavailable
      IO_MISSING = (
        is.na(TSO) |
          TSO <= 0 |
          is.na(IOR)
      )
    ) |>
    dplyr::arrange(permno, rdate)
}

#' Process one first-vintage 13F holdings chunk
process_13f_holdings_chunk <- function(
    holdings,
    manager_vintages,
    name_history,
    crsp_quarterly,
    required_firm_quarters = NULL
) {
  vintage_keys <- c("rdate", "fdate", "mgrno")
  .ownership_require_columns(manager_vintages, vintage_keys, "Manager vintages")
  manager_fields <- c(vintage_keys, intersect(
    c("NumInst", "First_Report", "Last_Report"), names(manager_vintages)
  ))

  mapped <- holdings |>
    dplyr::inner_join(
      dplyr::select(manager_vintages, dplyr::all_of(manager_fields)),
      by = vintage_keys,
      relationship = "many-to-one"
    ) |>
    map_holdings_to_permno(name_history, report_date_col = "rdate")

  if (!is.null(required_firm_quarters)) {
    mapped <- dplyr::semi_join(mapped, required_firm_quarters, by = c("permno", "rdate"))
  }

  mapped |>
    adjust_13f_shares(crsp_quarterly) |>
    aggregate_13f_holdings()
}

#' Consolidate separately aggregated 13F holdings chunks
combine_13f_aggregates <- function(holdings) {
  .ownership_require_columns(
    holdings, c("permno", "rdate", "mgrno", "shares_adj", "n_source_rows", "n_cusips"),
    "Aggregated holdings"
  )
  group_cols <- .ownership_manager_keys(holdings)

  holdings |>
    dplyr::group_by(
      dplyr::across(
        dplyr::all_of(group_cols)
      )
    ) |>
    dplyr::summarise(
      shares_adj =
        sum(shares_adj, na.rm = TRUE),
      
      n_source_rows =
        sum(n_source_rows, na.rm = TRUE),
      
      n_cusips =
        sum(n_cusips, na.rm = TRUE),
      
      .groups = "drop"
    )
}
