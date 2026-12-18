# Date-based record matching helpers --------------------------------------

# One rule for both helpers below, so they always agree.
# A missing start means "valid since the beginning"; a missing end means "still
# valid". A record with neither date is not treated as a match.
.date_match_score <- function(asof, start, end) {
  overlap <- !is.na(asof) &
    (!is.na(start) | !is.na(end)) &
    (is.na(start) | start <= asof) &
    (is.na(end) | asof <= end)

  distance <- pmin(
    abs(as.numeric(start - asof)),
    abs(as.numeric(asof - end)),
    na.rm = TRUE
  )
  distance[overlap] <- 0

  list(overlap = overlap, distance = distance)
}

#' Select the best dated record within each group
#'
#' Prefers a record whose validity interval contains the as-of date. Missing
#' start dates are treated as open-ended in the past, and missing end dates are
#' treated as open-ended in the future. If no interval overlaps, the function
#' chooses the record with the nearest known interval boundary.
#'
#' @param df A data frame containing candidate records.
#' @param id_col Character vector naming the column or columns that identify
#'   each matching observation.
#' @param asof_col Column containing the date to be matched.
#' @param start_col Column containing the beginning of the validity interval.
#' @param end_col Column containing the end of the validity interval.
#'
#' @param require_overlap If TRUE, drop records not valid on the as-of date
#'   instead of falling back to the nearest one.
#'
#' @return The input data frame with one candidate retained per ID group.
pick_best_by_date <- function(
    df,
    id_col,
    asof_col = "asof",
    start_col = "namedt",
    end_col = "nameenddt",
    require_overlap = FALSE
) {
  required_cols <- c(
    id_col,
    asof_col,
    start_col,
    end_col
  )
  
  missing_cols <- setdiff(
    required_cols,
    names(df)
  )
  
  if (length(missing_cols) > 0L) {
    stop(
      "Missing required column(s): ",
      paste(missing_cols, collapse = ", "),
      call. = FALSE
    )
  }
  
  result <- df |>
    dplyr::mutate(
      ._original_order = dplyr::row_number(),
      ._asof = as.Date(.data[[asof_col]]),
      ._start = as.Date(.data[[start_col]]),
      ._end = as.Date(.data[[end_col]])
    )
  
  if (any(is.na(result$._asof))) {
    stop(
      "The as-of date contains missing values.",
      call. = FALSE
    )
  }
  
  invalid_interval <- (
    !is.na(result$._start) &
      !is.na(result$._end) &
      result$._start > result$._end
  )
  
  if (any(invalid_interval)) {
    stop(
      "At least one validity interval has a start date after its end date.",
      call. = FALSE
    )
  }
  
  # Each matching group should represent one observation with one as-of date.
  inconsistent_asof <- result |>
    dplyr::group_by(
      dplyr::across(
        dplyr::all_of(id_col)
      )
    ) |>
    dplyr::summarise(
      ._n_asof =
        dplyr::n_distinct(._asof),
      .groups = "drop"
    ) |>
    dplyr::filter(
      ._n_asof > 1L
    )
  
  if (nrow(inconsistent_asof) > 0L) {
    stop(
      "At least one ID group contains more than one as-of date. ",
      "Add additional columns to `id_col` so that each group represents ",
      "one matching observation.",
      call. = FALSE
    )
  }
  
  score <- .date_match_score(result$._asof, result$._start, result$._end)
  result$._date_overlap <- score$overlap
  result$._date_distance <- score$distance

  if (isTRUE(require_overlap)) {
    result <- result[result$._date_overlap, , drop = FALSE]
  }

  result <- result |>
    dplyr::group_by(
      dplyr::across(
        dplyr::all_of(id_col)
      )
    ) |>
    dplyr::arrange(
      dplyr::desc(._date_overlap),
      is.na(._date_distance),
      ._date_distance,
      ._original_order,
      .by_group = TRUE
    ) |>
    dplyr::slice_head(n = 1L) |>
    dplyr::ungroup() |>
    dplyr::select(
      -dplyr::starts_with("._")
    )
  
  result
}

rank_matches_by_date <- function(
    df,
    id_col,
    asof_col = "asof",
    start_col = "namedt",
    end_col = "nameenddt"
) {
  required_cols <- c(id_col, asof_col, start_col, end_col)

  missing_cols <- setdiff(required_cols, names(df))

  if (length(missing_cols) > 0L) {
    stop(
      "Missing required column(s): ",
      paste(missing_cols, collapse = ", "),
      call. = FALSE
    )
  }

  asof <- as.Date(df[[asof_col]])
  start <- as.Date(df[[start_col]])
  end <- as.Date(df[[end_col]])

  score <- .date_match_score(asof, start, end)
  overlap <- score$overlap
  distance <- score$distance

  df |>
    dplyr::mutate(
      date_overlap = .env$overlap,
      date_distance_days = .env$distance
    ) |>
    dplyr::group_by(
      dplyr::across(dplyr::all_of(id_col))
    ) |>
    dplyr::arrange(
      dplyr::desc(date_overlap),
      is.na(date_distance_days),
      date_distance_days,
      .by_group = TRUE
    ) |>
    dplyr::mutate(
      date_match_rank = dplyr::row_number()
    ) |>
    dplyr::ungroup()
}
