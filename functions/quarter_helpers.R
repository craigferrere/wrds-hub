# Quarter-date utilities ---------------------------------------------------

#' Return the quarter-end date containing x
#'
#' @param x A Date or value coercible to Date.
#' @return A Date vector giving the last day of each observation's quarter.
qend <- function(x) {
  lubridate::ceiling_date(
    as.Date(x),
    unit = "quarter"
  ) -
    lubridate::days(1)
}


#' Return the quarter-end immediately before the quarter containing x
#'
#' @param x A Date or value coercible to Date.
#' @return A Date vector giving the previous calendar quarter-end.
qend_prev <- function(x) {
  lubridate::floor_date(
    as.Date(x),
    unit = "quarter"
  ) -
    lubridate::days(1)
}


#' Generate a sequence of calendar quarter-end dates
#'
#' @param from Beginning date.
#' @param to Ending date.
#' @return A Date vector of quarter-end dates from the quarter containing
#'   `from` through the quarter containing `to`.
qseq <- function(from, to) {
  from <- as.Date(from)
  to <- as.Date(to)
  
  if (
    length(from) != 1L ||
    length(to) != 1L
  ) {
    stop(
      "`from` and `to` must each contain exactly one date.",
      call. = FALSE
    )
  }
  
  if (
    is.na(from) ||
    is.na(to)
  ) {
    stop(
      "`from` and `to` cannot be missing.",
      call. = FALSE
    )
  }
  
  if (from > to) {
    return(as.Date(character()))
  }
  
  quarter_starts <- seq.Date(
    from = lubridate::floor_date(
      from,
      unit = "quarter"
    ),
    to = lubridate::floor_date(
      to,
      unit = "quarter"
    ),
    by = "quarter"
  )
  
  qend(quarter_starts)
}

#' Convert a date or quarter-end date to a sequential quarter index
#'
#' @param qe A Date or value coercible to Date.
#' @return An integer vector that increases by one each calendar quarter.
q_index <- function(qe) {
  qe <- as.Date(qe)
  
  lubridate::year(qe) * 4L +
    lubridate::quarter(qe)
}
  
  #' Add or subtract calendar quarters from a date
  #'
  #' @param x A Date or value coercible to Date.
  #' @param n Number of quarters to shift. Negative values move backward.
  #' @return A Date vector giving the quarter-end n quarters away.
  q_offset <- function(x, n) {
    x <- qend(x)
    
    qend(
      lubridate::add_with_rollback(
        x,
        lubridate::period(month = 3L * n)
      )
    )
  }

last_observable_quarter <- function(event_date) {
  
  event_date <- as.Date(event_date)
  
  dplyr::if_else(
    event_date == qend(event_date),
    qend(event_date),
    qend_prev(event_date)
  )
}