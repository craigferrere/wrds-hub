# Event-study panel helpers -----------------------------------------------

#' Add quarter-relative event time
add_quarter_event_time <- function(data, observation_date_col, event_date_col, output_col = "event_time", overwrite = FALSE) {
  required <- c(observation_date_col, event_date_col)
  missing <- setdiff(required, names(data))

  if (length(missing) > 0L) {stop("Missing required column(s): ", paste(missing, collapse = ", "), call. = FALSE)}
  
  if (output_col %in% names(data) && !isTRUE(overwrite)) {stop("Output column already exists: ", output_col, call. = FALSE)}
  
  data[[output_col]] <-
    q_index(as.Date(data[[observation_date_col]])) -
    q_index(as.Date(data[[event_date_col]]))
  
  data
}

#' Assign event-study buckets
assign_event_buckets <- function(event_time, pre_min = -4L, post_max = 4L) {
  pre_min <- as.integer(pre_min)
  post_max <- as.integer(post_max)
  
  if (length(pre_min) != 1L || length(post_max) != 1L || is.na(pre_min) || is.na(post_max) || pre_min > -2L || post_max < 3L) {
    stop("pre_min must be at most -2 and post_max must be at least 3.", call. = FALSE)
  }
  
  dplyr::case_when(
    event_time >= pre_min & event_time <= -2L ~
      paste0("t_", pre_min, "_to_-2"),
    
    event_time == -1L ~
      "t_-1_baseline",
    
    event_time == 0L ~
      "t_0",
    
    event_time >= 1L & event_time <= 2L ~
      "t_1_to_2",
    
    event_time >= 3L & event_time <= post_max ~
      paste0("t_3_to_", post_max),
    
    event_time < pre_min ~
      "pre_window",
    
    event_time > post_max ~
      "post_window",
    
    TRUE ~
      NA_character_
  )
}


#' Build a deal-relative firm-quarter panel
build_deal_event_panel <- function(deals, firm_quarter_panel, firm_permno_col, firm_type, event_date_col = "t_0", observation_date_col = "rdate", completion_date_col = "t_end", truncate_at_completion = FALSE, restrict_to_window = FALSE,
    pre_window_min = -4L, post_window_max = 4L) {
  required_deals <- c("master_deal_no", firm_permno_col, event_date_col)

  required_panel <- c("permno", observation_date_col)
  
  if (isTRUE(truncate_at_completion)) {required_deals <- c(required_deals, completion_date_col)}

  missing_deals <- setdiff(required_deals, names(deals))
  missing_panel <- setdiff(required_panel, names(firm_quarter_panel))

  if (length(missing_deals) > 0L) {stop("Deals missing columns: ", paste(missing_deals, collapse = ", "), call. = FALSE)}

  if (length(missing_panel) > 0L) {stop("Firm-quarter panel missing columns: ", paste(missing_panel, collapse = ", "), call. = FALSE)}
  
  duplicate_deals <- deals %>% count(master_deal_no, name = "n") %>% filter(n > 1L)
  
  if (nrow(duplicate_deals) > 0L) {stop("Deals contains duplicate master_deal_no values.", call. = FALSE)}
  
  duplicate_firm_quarters <- firm_quarter_panel %>% count(permno, .data[[observation_date_col]], name = "n") %>% filter(n > 1L)
  
  if (nrow(duplicate_firm_quarters) > 0L) {stop("Firm-quarter panel contains duplicate PERMNO-date observations.", call. = FALSE)}

  panel <- deals %>%
    filter(!is.na(.data[[firm_permno_col]])) %>%
    inner_join(firm_quarter_panel, by = stats::setNames("permno", firm_permno_col), relationship = "many-to-many") %>%
    mutate(
      firm_permno =
        as.integer(.data[[firm_permno_col]]),
      
      firm_type =
        .env$firm_type
    ) %>%
    add_quarter_event_time(
      observation_date_col = observation_date_col,
      event_date_col = event_date_col,
      output_col = "event_time"
    ) %>%
    mutate(
      event_bucket = assign_event_buckets(
        event_time,
        pre_min = pre_window_min,
        post_max = post_window_max
      )
    )
  
  if (isTRUE(truncate_at_completion)) {
    panel <- panel %>%
      filter(
        .data[[observation_date_col]] <=
          .data[[completion_date_col]]
      )
  }
  
  if (isTRUE(restrict_to_window)) {
    panel <- panel %>%
      filter_event_window(
        event_time_col = "event_time",
        min_event_time = pre_window_min,
        max_event_time = post_window_max
      )
  }
  
  panel %>% arrange(master_deal_no, firm_permno, event_time)
}

#' Keep observations inside an event-time window
filter_event_window <- function(data, event_time_col = "event_time", min_event_time = -4L, max_event_time = 4L) {
  if (!event_time_col %in% names(data)) {stop("Event-time column not found: ", event_time_col, call. = FALSE)}
  
  data |> dplyr::filter(.data[[event_time_col]] >= min_event_time, .data[[event_time_col]] <= max_event_time)
}

#' Select deals with nonmissing baseline firm-quarter data
select_event_deals <- function(
    deals,
    firm_quarter_panel,
    firm_permno_col = "target_permno",
    baseline_date_col = "t_m1",
    baseline_outcome_col = "IOR",
    sample_n = NULL,
    rank_col = "deal_value"
) {
  required_deals <- c(
    "master_deal_no",
    firm_permno_col,
    baseline_date_col,
    rank_col
  )
  
  required_panel <- c(
    "permno",
    "rdate",
    baseline_outcome_col
  )
  
  missing_deals <- setdiff(
    required_deals,
    names(deals)
  )
  
  missing_panel <- setdiff(
    required_panel,
    names(firm_quarter_panel)
  )
  
  if (length(missing_deals) > 0L) {
    stop(
      "Deals missing columns: ",
      paste(missing_deals, collapse = ", "),
      call. = FALSE
    )
  }
  
  if (length(missing_panel) > 0L) {
    stop(
      "Firm-quarter panel missing columns: ",
      paste(missing_panel, collapse = ", "),
      call. = FALSE
    )
  }
  
  baseline_available <- firm_quarter_panel %>%
    filter(
      !is.na(.data[[baseline_outcome_col]])
    ) %>%
    distinct(
      permno,
      rdate
    )
  
  selected <- deals %>%
    mutate(
      "{firm_permno_col}" :=
        as.integer(.data[[firm_permno_col]])
    ) %>%
    filter(
      !is.na(.data[[firm_permno_col]])
    ) %>%
    semi_join(
      baseline_available,
      by = stats::setNames(
        c("permno", "rdate"),
        c(firm_permno_col, baseline_date_col)
      )
    ) %>%
    arrange(
      desc(.data[[rank_col]])
    ) %>%
    distinct(
      master_deal_no,
      .keep_all = TRUE
    )
  
  if (!is.null(sample_n)) {
    selected <- selected %>%
      slice_head(
        n = as.integer(sample_n)
      )
  }
  
  selected
}
