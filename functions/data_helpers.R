# General data-cleaning and transformation helpers

percent <- function(x, digits = 1L) {
  paste0(round(100 * x, digits), "%")
}

# Convert blank strings to NA
empty_to_na <- function(x) {
  x <- trimws(as.character(x))
  x[x == ""] <- NA_character_
  x
}

normalize_text <- function(x) {
  x <- as.character(x)
  x <- trimws(x)
  x <- gsub("\\s+", " ", x)
  empty_to_na(x)
}

# Extract the first integer identifier from a semicolon-delimited field
first_integer_id <- function(x) {
  x <- as.character(x)
  first <- trimws(sub(";.*$", "", x))
  first[first == ""] <- NA_character_

  suppressWarnings(as.integer(first))
}

split_integer_ids <- function(x, separator = ";") {
  pieces <- strsplit(
    as.character(x),
    split = separator,
    fixed = TRUE
  )

  values <- trimws(unlist(pieces, use.names = FALSE))
  values <- values[nzchar(values)]

  unique(suppressWarnings(as.integer(values[!is.na(values)])))
}

# Keep the earliest vintage within each ID-date group
keep_first_vintage <- function(
    data,
    id_col,
    report_date_col,
    vintage_date_col
) {
  data |>
    dplyr::arrange(
      dplyr::across(dplyr::all_of(c(
        id_col,
        report_date_col,
        vintage_date_col
      )))
    ) |>
    dplyr::group_by(
      dplyr::across(dplyr::all_of(c(
        id_col,
        report_date_col
      )))
    ) |>
    dplyr::slice_head(n = 1L) |>
    dplyr::ungroup()
}


# Mark the boundaries of uninterrupted reporting spells
mark_reporting_spells <- function(
    data,
    id_col,
    date_col,
    max_gap_days = 100L
) {
  data |>
    dplyr::arrange(
      dplyr::across(dplyr::all_of(c(id_col, date_col)))
    ) |>
    dplyr::group_by(
      dplyr::across(dplyr::all_of(id_col))
    ) |>
    dplyr::mutate(
      ._report_date = as.Date(.data[[date_col]]),

      First_Report = dplyr::if_else(
        dplyr::row_number() == 1L |
          as.numeric(._report_date - dplyr::lag(._report_date)) >
          max_gap_days,
        1L,
        0L,
        missing = 1L
      ),

      Last_Report = dplyr::if_else(
        dplyr::row_number() == dplyr::n() |
          as.numeric(dplyr::lead(._report_date) - ._report_date) >
          max_gap_days,
        1L,
        0L,
        missing = 1L
      )
    ) |>
    dplyr::ungroup() |>
    dplyr::select(-._report_date)
}

# Standardize a column containing identifiers
clean_id_column <- function(
    data,
    id_col,
    output_col = "id",
    keep_missing = FALSE,
    deduplicate = FALSE
) {
  if (!id_col %in% names(data)) {
    stop(
      "Identifier column not found: ",
      id_col,
      call. = FALSE
    )
  }

  out <- data |>
    dplyr::mutate(
      "{output_col}" := trimws(as.character(.data[[id_col]])),
      "{output_col}" := dplyr::na_if(.data[[output_col]], "")
    )

  if (!isTRUE(keep_missing)) {
    out <- out |>
      dplyr::filter(!is.na(.data[[output_col]]))
  }

  if (isTRUE(deduplicate)) {
    out <- out |>
      dplyr::distinct(.data[[output_col]], .keep_all = TRUE)
  }

  out
}

# Standardize text and convert to upper case
normalize_upper <- function(x) {
  x <- normalize_text(x)
  toupper(x)
}

# Standardize company names for matching
#
# Ignores case and punctuation, and removes legal endings ("Inc.", "L.P.",
# "Holdings") until none is left. At least one word is always kept, so a
# company actually called "Group" does not become blank.
normalize_company_name <- function(x) {
  x <- toupper(as.character(x))

  # EDGAR and Compustat tags such as "/NEW/" or "/DE/"
  x <- gsub("/ *[A-Z]{2,5} */ *$", " ", x)

  # Join initials and apostrophes first: "L.P." -> "LP", "MACY'S" -> "MACYS"
  x <- gsub("['’]", "", x)
  x <- gsub("\\b([A-Z])\\.(?=[A-Z]\\b)", "\\1", x, perl = TRUE)
  x <- gsub("&", " AND ", x, fixed = TRUE)
  x <- gsub("[^[:alnum:] ]", " ", x)
  x <- normalize_text(x)

  endings <- paste(
    c(
      "INCORPORATED", "INC", "CORPORATION", "CORP", "COMPANY", "CO",
      "LIMITED", "LTD", "LLC", "LLP", "LP", "PLC",
      "HOLDINGS", "HOLDING", "GROUP"
    ),
    collapse = "|"
  )
  # "AND CO" must go as a unit, or "KKR & Co." would end in "AND".
  pattern <- paste0("^(.*\\S) (AND )?(", endings, ")$")

  repeat {
    shorter <- sub(" AND$", "", sub(pattern, "\\1", x))
    if (identical(shorter, x)) break
    x <- shorter
  }

  normalize_text(x)
}

# Count missing values by column
na_count <- function(data) {
  data.frame(
    variable = names(data),
    missing = vapply(
      data,
      function(x) sum(is.na(x)),
      numeric(1)
    ),
    row.names = NULL
  )
}

# Percent missing by column
pct_missing <- function(data) {
  data.frame(
    variable = names(data),
    pct_missing = vapply(
      data,
      function(x) mean(is.na(x)),
      numeric(1)
    ),
    row.names = NULL
  )
}

# Find duplicate records
find_duplicates <- function(data, cols) {
  data |>
    dplyr::group_by(
      dplyr::across(
        dplyr::all_of(cols)
      )
    ) |>
    dplyr::filter(
      dplyr::n() > 1
    ) |>
    dplyr::ungroup()
}

# Stop if identifiers are not unique
assert_unique <- function(data, cols) {
  dupes <- data |>
    dplyr::count(
      dplyr::across(
        dplyr::all_of(cols)
      )
    ) |>
    dplyr::filter(n > 1)
  
  if (nrow(dupes) > 0) {
    stop(
      paste(
        "Identifiers are not unique:",
        paste(cols, collapse = ", ")
      ),
      call. = FALSE
    )
  }
  
  invisible(TRUE)
}

# Quick join diagnostics
join_rate <- function(left, right, by) {
  
  matched <- left |>
    dplyr::semi_join(
      right,
      by = by
    )
  
  tibble::tibble(
    left_rows = nrow(left),
    matched_rows = nrow(matched),
    unmatched_rows = nrow(left) - nrow(matched),
    match_rate = nrow(matched) / nrow(left)
  )
}

# Quick dataset summary
quick_summary <- function(data) {
  
  tibble::tibble(
    rows = nrow(data),
    columns = ncol(data),
    duplicate_rows = sum(duplicated(data)),
    total_missing = sum(is.na(data)),
    memory_mb =
      round(
        as.numeric(object.size(data)) /
          1024^2,
        2
      )
  )
}

# Count unique values
count_unique <- function(data, col) {
  
  data |>
    dplyr::summarise(
      n_unique =
        dplyr::n_distinct(
          .data[[col]]
        )
    ) |>
    dplyr::pull(n_unique)
}

# Numeric variable summary
value_summary <- function(x) {
  
  tibble::tibble(
    n = sum(!is.na(x)),
    missing = sum(is.na(x)),
    mean = mean(x, na.rm = TRUE),
    median = stats::median(x, na.rm = TRUE),
    min = min(x, na.rm = TRUE),
    max = max(x, na.rm = TRUE)
  )
}

clean_cusip <- function(x, n = 6L) {
  if (
    length(n) != 1L ||
    is.na(n) ||
    n < 1L
  ) {
    stop(
      "`n` must be one positive integer.",
      call. = FALSE
    )
  }
  
  x <- x |>
    as.character() |>
    trimws() |>
    toupper() |>
    gsub(
      pattern = "[^A-Z0-9]",
      replacement = ""
    )
  
  x[x == ""] <- NA_character_
  x <- substr(x, 1L, n)
  x[nchar(x) != n] <- NA_character_
  
  x
}
