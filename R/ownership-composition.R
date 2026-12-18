# Jaccard similarity of two holder sets. Missing IDs are excluded.
.ownership_jaccard <- function(set_a, set_b) {
  a <- unique(as.character(set_a[!is.na(set_a)]))
  b <- unique(as.character(set_b[!is.na(set_b)]))
  combined <- union(a, b)
  if (!length(combined)) return(NA_real_)
  length(intersect(a, b)) / length(combined)
}

# Aggregate repeated holder IDs before comparing portfolio weights.
.ownership_cosine <- function(a, b) {
  if (!length(a) || !length(b)) return(NA_real_)
  # Scale first to avoid overflow when squaring large positions.
  a <- a / max(a)
  b <- b / max(b)
  common <- intersect(names(a), names(b))
  sum(a[common] * b[common]) / (sqrt(sum(a^2)) * sqrt(sum(b^2)))
}

.ownership_weights <- function(ids, weights) {
  if (length(ids) != length(weights) || !is.numeric(weights) ||
      any(!is.finite(weights) | weights < 0)) {
    stop("Each holder needs a finite, nonnegative weight.", call. = FALSE)
  }
  ids <- as.character(ids)
  if (any(is.na(ids) | !nzchar(trimws(ids)))) {
    stop("Each position needs a holder ID.", call. = FALSE)
  }
  positive <- weights > 0
  if (!any(positive)) return(stats::setNames(numeric(), character()))
  totals <- rowsum(as.double(weights[positive]), ids[positive], reorder = FALSE)
  if (any(!is.finite(totals))) stop("Holder totals must be finite.", call. = FALSE)
  stats::setNames(as.numeric(totals), rownames(totals))
}

# Compare complete, same-basis holdings for two endpoints.
compare_owner_snapshots <- function(before, after, id_col = NULL, shares_col = NULL,
                                    by = character(), tso_before = NULL, tso_after = NULL) {
  if (!is.data.frame(before) || !is.data.frame(after)) {
    stop("Supply two data frames of holdings.", call. = FALSE)
  }
  common <- intersect(names(before), names(after))
  id_col <- if (is.null(id_col)) intersect(c("manager_number", "mgrno"), common)[1L] else id_col
  shares_col <- if (is.null(shares_col)) intersect(c("shares_adj", "shares"), common)[1L] else shares_col
  if (length(id_col) != 1L || length(shares_col) != 1L ||
      any(!c(id_col, shares_col, by) %in% common)) {
    stop("Both snapshots must contain the holder, share, and requested group columns.", call. = FALSE)
  }
  if (anyDuplicated(by) || any(by %in% c(id_col, shares_col, ".snapshot", ".group",
      "holder_id", "shares_before", "shares_after", "shares_change", "flow_type",
      names(.ownership_summary(numeric(), numeric(), numeric(), numeric()))))) {
    stop("Use distinct group columns that do not overlap the result fields.", call. = FALSE)
  }
  if (xor(is.null(tso_before), is.null(tso_after))) {
    stop("Supply shares outstanding for both endpoints or omit both.", call. = FALSE)
  }
  snapshots <- list(before = before, after = after)
  for (x in snapshots) {
    coverage <- attr(x, "coverage")
    if ("quarter unavailable in S34" %in% coverage$status) {
      stop("An input includes a quarter unavailable in S34.", call. = FALSE)
    }
    if (anyNA(x[by])) stop("Snapshot group columns cannot be missing.", call. = FALSE)
  }
  # Combine group keys only. Source snapshots can carry unrelated columns.
  groups <- dplyr::distinct(dplyr::bind_rows(before[by], after[by]))
  if (!length(by)) groups <- tibble::new_tibble(list(), nrow = 1L)
  groups$.group <- seq_len(nrow(groups))
  if (length(by)) {
    before <- dplyr::inner_join(before, groups, by = by, relationship = "many-to-one")
    after <- dplyr::inner_join(after, groups, by = by, relationship = "many-to-one")
  } else {
    before$.group <- rep(1L, nrow(before))
    after$.group <- rep(1L, nrow(after))
  }
  earlier <- split(before, before$.group)
  later <- split(after, after$.group)
  resolve_tso <- function(rows, value) {
    if (is.null(value)) return(NA_real_)
    if (is.character(value) && length(value) == 1L) {
      if (!value %in% names(rows)) stop("Unknown shares-outstanding column: ", value, call. = FALSE)
      value <- unique(rows[[value]])
      if (!length(value)) return(NA_real_)
    }
    if (!is.numeric(value) || length(value) != 1L || !is.finite(value) || value <= 0) {
      stop("Shares outstanding must be one positive number per endpoint and group.", call. = FALSE)
    }
    as.numeric(value)
  }
  changes <- vector("list", nrow(groups))
  totals <- vector("list", nrow(groups))
  for (i in seq_len(nrow(groups))) {
    group <- groups[i, by, drop = FALSE]
    a <- earlier[[as.character(i)]]
    b <- later[[as.character(i)]]
    if (is.null(a)) a <- before[0L, ]
    if (is.null(b)) b <- after[0L, ]
    for (x in list(a, b)) {
      for (col in intersect(c("report_date", "rdate"), names(x))) {
        if (length(unique(x[[col]])) > 1L) {
          stop("Each group must have one reporting date per snapshot.", call. = FALSE)
        }
      }
    }
    wa <- .ownership_weights(a[[id_col]], a[[shares_col]])
    wb <- .ownership_weights(b[[id_col]], b[[shares_col]])
    holders <- union(names(wa), names(wb))
    shares_a <- dplyr::coalesce(unname(wa[holders]), 0)
    shares_b <- dplyr::coalesce(unname(wb[holders]), 0)
    changes[[i]] <- dplyr::bind_cols(group[rep(1L, length(holders)), , drop = FALSE],
      tibble::tibble(holder_id = holders, shares_before = shares_a, shares_after = shares_b,
        shares_change = shares_b - shares_a,
        flow_type = dplyr::case_when(
          shares_a == 0 ~ "Entrant", shares_b == 0 ~ "Exiter", TRUE ~ "Stayer")))
    totals[[i]] <- dplyr::bind_cols(group, .ownership_summary(
      shares_a, shares_b, wa, wb, resolve_tso(a, tso_before), resolve_tso(b, tso_after)))
  }
  empty_positions <- dplyr::bind_cols(groups[0L, by, drop = FALSE], tibble::tibble(
    holder_id = character(), shares_before = numeric(), shares_after = numeric(),
    shares_change = numeric(), flow_type = character()))
  empty_summary <- dplyr::bind_cols(groups[0L, by, drop = FALSE],
    .ownership_summary(numeric(), numeric(), numeric(), numeric())[0L, ])
  positions <- dplyr::bind_rows(c(list(empty_positions), changes))
  summary <- dplyr::bind_rows(c(list(empty_summary), totals))
  list(summary = summary, positions = positions)
}

.ownership_summary <- function(a, b, wa, wb, tso_a = NA_real_, tso_b = NA_real_) {
  entrants <- a == 0 & b > 0
  exiters <- a > 0 & b == 0
  stayers <- a > 0 & b > 0
  entry <- sum(b[entrants])
  exit <- sum(a[exiters])
  stayer_change <- sum(b[stayers] - a[stayers])
  net <- entry - exit + stayer_change
  tibble::tibble(n_entrants = sum(entrants), n_exiters = sum(exiters), n_stayers = sum(stayers),
    shares_before_total = sum(a), shares_after_total = sum(b),
    shares_entry = entry, shares_exit = exit, shares_stayer_change = stayer_change, shares_net = net,
    jaccard = .ownership_jaccard(names(wa), names(wb)),
    cosine = .ownership_cosine(wa, wb),
    tso_before = tso_a, tso_after = tso_b,
    flow_change_pp = 100 * net / tso_a,
    denominator_effect_pp = 100 * sum(b) * (1 / tso_b - 1 / tso_a),
    ownership_change_pp = 100 * (sum(b) / tso_b - sum(a) / tso_a))
}
