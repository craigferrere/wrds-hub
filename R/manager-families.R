# Resolve a reporting manager to a research family using dated evidence.
get_manager_families <- function(manager_number, report_date, file_date = NULL,
                                 crosswalk = NULL, brand_proxy = FALSE,
                                 con = wrds_start(reference = FALSE)) {
  n <- length(manager_number)
  if (!n || !length(report_date) %in% c(1L, n) ||
      (!is.null(file_date) && !length(file_date) %in% c(1L, n))) {
    stop("Supply manager numbers and one report date per manager or one shared date.", call. = FALSE)
  }
  number <- suppressWarnings(as.numeric(manager_number))
  if (any(!is.finite(number) | number <= 0 | number != floor(number))) {
    stop("Manager numbers must be positive whole numbers.", call. = FALSE)
  }
  dates <- rep(as.Date(report_date), length.out = n)
  files <- rep(if (is.null(file_date)) as.Date(NA) else as.Date(file_date), length.out = n)
  if (anyNA(dates)) stop("Each manager needs a valid report date.", call. = FALSE)
  reviewed <- .wrds_family_crosswalk(crosswalk)

  input <- tibble::tibble(manager_number = number, report_date = dates, file_date = files)
  keys <- dplyr::distinct(input)
  keys$key_id <- seq_len(nrow(keys))
  batches <- split(keys, ceiling(keys$key_id / 500))
  found <- dplyr::bind_rows(lapply(batches, function(batch) {
    values <- glue::glue_sql("({batch$key_id}::integer, {batch$manager_number}::double precision,
                             {batch$report_date}::date, {batch$file_date}::date)", .con = con)
    values <- DBI::SQL(paste(values, collapse = ", "))
    quarters <- unique(batch$report_date)
    DBI::dbGetQuery(con, glue::glue_sql(
      "WITH requested(key_id, mgrno, rdate, fdate) AS (VALUES {values}),
       reports AS (
         SELECT r.key_id, m.mgrname, m.fdate,
                dense_rank() OVER (PARTITION BY r.key_id ORDER BY m.fdate) AS vintage_rank
         FROM requested r JOIN tr_13f.s34type1 m
           ON m.mgrno = r.mgrno AND m.rdate = r.rdate
          AND (r.fdate IS NULL OR m.fdate = r.fdate)
         WHERE m.rdate IN ({quarters*}) AND m.fdate IS NOT NULL
       )
       SELECT DISTINCT key_id, mgrname AS manager_name, fdate AS matched_file_date
       FROM reports WHERE vintage_rank = 1", .con = con))
  }))
  result <- .wrds_assign_manager_families(keys, found, reviewed, brand_proxy)
  dplyr::left_join(dplyr::left_join(input, keys, by = names(input), relationship = "many-to-one"),
                   result, by = "key_id", relationship = "many-to-one") |>
    dplyr::select(-key_id)
}

# Join the review result to the holdings without multiplying holding rows.
add_manager_families <- function(owners, crosswalk = NULL, brand_proxy = FALSE,
                                 con = wrds_start(reference = FALSE)) {
  by <- c("manager_number", "report_date", "file_date")
  output <- c("family_id", "family_basis", "family_source")
  if (!all(by %in% names(owners))) stop("Supply output from get_owners().", call. = FALSE)
  if (any(output %in% names(owners))) stop("Holdings already have family columns.", call. = FALSE)
  if (!nrow(owners)) {
    for (column in output) owners[[column]] <- character()
    return(owners)
  }
  keys <- dplyr::distinct(owners[by])
  if ("manager_name" %in% names(owners)) {
    # get_owners() already fetched the manager name for the selected vintage.
    keys$key_id <- seq_len(nrow(keys))
    reports <- dplyr::distinct(owners[c(by, "manager_name")]) |>
      dplyr::inner_join(keys, by = by, relationship = "many-to-one") |>
      dplyr::rename(matched_file_date = file_date)
    assigned <- .wrds_assign_manager_families(
      keys, reports, .wrds_family_crosswalk(crosswalk), brand_proxy
    )
    families <- dplyr::left_join(keys, assigned, by = "key_id", relationship = "one-to-one")
  } else {
    families <- get_manager_families(keys$manager_number, keys$report_date, keys$file_date,
                                     crosswalk, brand_proxy, con)
  }
  dplyr::left_join(owners, families[c(by, output)], by = by, relationship = "many-to-one")
}

.wrds_family_crosswalk <- function(crosswalk) {
  fields <- c("manager_number", "family_id", "valid_from", "valid_to", "source")
  if (is.null(crosswalk)) return(NULL)
  if (is.character(crosswalk) && length(crosswalk) == 1L) {
    crosswalk <- utils::read.csv(crosswalk, colClasses = "character", na.strings = c("", "NA"))
  }
  if (!is.data.frame(crosswalk) || !all(fields %in% names(crosswalk))) {
    stop("Crosswalk must include ", paste(fields, collapse = ", "), ".", call. = FALSE)
  }
  crosswalk <- crosswalk[fields]
  crosswalk$manager_number <- suppressWarnings(as.numeric(crosswalk$manager_number))
  crosswalk$family_id <- trimws(as.character(crosswalk$family_id))
  crosswalk$source <- trimws(as.character(crosswalk$source))
  crosswalk$valid_from <- as.Date(crosswalk$valid_from)
  crosswalk$valid_to <- as.Date(crosswalk$valid_to)
  invalid <- with(crosswalk, !is.finite(manager_number) | manager_number <= 0 |
    manager_number != floor(manager_number) | is.na(valid_from) | is.na(family_id) |
    !nzchar(family_id) | startsWith(family_id, "BRAND:") | is.na(source) |
    !nzchar(source) | (!is.na(valid_to) & valid_to < valid_from))
  if (any(invalid)) stop("Crosswalk contains invalid IDs, dates, or source references.", call. = FALSE)
  crosswalk
}

.wrds_family_brand <- function(name) {
  # The seven brand rules come from moom-tested/analysis/helpers_family.R.
  patterns <- c(BLACKROCK = "BLACKROCK", VANGUARD = "VANGUARD",
    STATE_STREET = "STATE STREET|SSGA", FIDELITY_US = "FIDELITY MGMT.*RESEARCH|FMR LLC|FMR CO",
    T_ROWE_PRICE = "T\\.? *ROWE PRICE", CAPITAL_GROUP = "CAPITAL (RESEARCH|WORLD|GROUP)",
    INVESCO = "INVESCO|AMVESCAP")
  matches <- names(patterns)[vapply(patterns, grepl, logical(1), x = toupper(name))]
  if (length(matches) == 1L) paste0("BRAND:", matches) else NA_character_
}

.wrds_assign_manager_families <- function(keys, found, reviewed, brand_proxy) {
  by_key <- split(found, found$key_id)
  by_manager <- if (is.null(reviewed)) list() else split(reviewed, reviewed$manager_number)
  result <- lapply(seq_len(nrow(keys)), function(i) {
    key <- keys[i, ]
    reports <- by_key[[as.character(key$key_id)]]
    name <- unique(trimws(reports$manager_name))
    name <- name[!is.na(name) & nzchar(name)]
    name <- if (length(name) == 1L) name else NA_character_
    review <- by_manager[[as.character(key$manager_number)]]
    if (!is.null(review)) {
      review <- review[review$valid_from <= key$report_date &
        (is.na(review$valid_to) | review$valid_to >= key$report_date), ]
    }
    ids <- unique(review$family_id)
    family <- NA_character_
    source <- NA_character_
    basis <- if (is.null(reports)) "no manager report" else "unmapped"
    if (length(ids) > 1L) {
      basis <- "conflicting reviewed mappings"
      source <- paste(sort(unique(review$source)), collapse = " | ")
    } else if (length(ids) == 1L) {
      family <- ids[[1L]]
      basis <- "reviewed dated mapping"
      source <- paste(sort(unique(review$source)), collapse = " | ")
    } else if (isTRUE(brand_proxy) && !is.na(name)) {
      family <- .wrds_family_brand(name)
      if (!is.na(family)) {
        basis <- "name-based brand proxy"
        source <- "MOOM sensitivity rules"
      }
    }
    tibble::tibble(key_id = key$key_id, manager_name = name,
      matched_file_date = if (is.null(reports)) as.Date(NA) else reports$matched_file_date[[1L]],
      family_id = family, family_basis = basis, family_source = source)
  })
  dplyr::bind_rows(result)
}
