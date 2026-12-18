# Find large owners whose holdings of every stock are absent in a quarter.
#
#   missing_owners("2026-03-31")
#
# An owner is listed if it held at least 1% of all reported shares, in 100 or
# more stocks, in any of the four quarters before. Selling one stock does not
# count. A listed owner may be missing from the data, or closed, merged or renumbered.
missing_owners <- function(date, vintage = c("first", "latest"), con = wrds_start(reference = FALSE)) {
  vintage <- match.arg(vintage)
  quarters <- sort(unique(.wrds_owner_quarter(as.Date(date))))
  quarters <- quarters[!is.na(quarters)]
  if (!length(quarters)) stop("Give at least one date.", call. = FALSE)
  .wrds_missing_owners(con, quarters, vintage)
}

# The quarter end itself, or the one before the date.
.wrds_owner_quarter <- function(date) {
  start <- lubridate::floor_date(date, "quarter")
  end <- lubridate::ceiling_date(start, "quarter", change_on_boundary = TRUE) - 1L
  result <- start - 1L
  at_end <- which(!is.na(date) & date == end)
  result[at_end] <- date[at_end]
  as.Date(result)
}

# k quarter ends later (or earlier, if negative).
.wrds_shift_quarter <- function(quarter, k) {
  start <- lubridate::floor_date(quarter, "quarter")
  as.Date(lubridate::ceiling_date(lubridate::`%m+%`(start, months(3L * k)), "quarter",
                                  change_on_boundary = TRUE) - 1L)
}

.wrds_owner_totals <- new.env()

# One row per manager: stocks and shares held. Kept for the rest of the session.
.wrds_load_owner_totals <- function(con, quarters, vintage) {
  key <- function(q) paste(vintage, q)
  need <- quarters[!vapply(key(quarters), exists, logical(1L), envir = .wrds_owner_totals, inherits = FALSE)]
  if (!length(need)) return(invisible())
  direction <- DBI::SQL(if (vintage == "first") "ASC" else "DESC")
  managers <- .wrds_owner_query(con, glue::glue_sql(
    "SELECT DISTINCT ON (rdate, mgrno) rdate, mgrno, mgrname, fdate FROM tr_13f.s34type1
     WHERE rdate IN ({need*}) AND fdate IS NOT NULL
     ORDER BY rdate, mgrno, fdate {direction}, mgrname NULLS LAST", .con = con))
  if (!nrow(managers)) return(invisible())
  files <- as.Date(unique(managers$fdate))
  held <- .wrds_owner_query(con, glue::glue_sql(
    "SELECT fdate, mgrno, count(*)::integer AS stocks, sum(shares) AS shares FROM tr_13f.s34type3
     WHERE fdate IN ({files*}) AND shares > 0 GROUP BY 1, 2", .con = con))
  managers$rdate <- as.Date(managers$rdate); managers$fdate <- as.Date(managers$fdate)
  held$fdate <- as.Date(held$fdate)
  rows <- merge(managers, held, by = c("fdate", "mgrno"))
  for (q in as.character(unique(managers$rdate))) {
    part <- rows[as.character(rows$rdate) == q, ]
    total <- sum(as.numeric(part$shares))
    assign(key(q), data.frame(manager_number = part$mgrno, manager_name = part$mgrname,
      stocks = part$stocks, share = as.numeric(part$shares) / total), envir = .wrds_owner_totals)
  }
  invisible()
}

.wrds_owner_query <- function(con, sql) DBI::dbGetQuery(con, sql)

.wrds_missing_owners <- function(con, quarters, vintage) {
  wanted <- sort(unique(do.call(c, lapply(-4:4, function(k) .wrds_shift_quarter(quarters, k)))))
  .wrds_load_owner_totals(con, wanted, vintage)
  get_q <- function(q) get0(paste(vintage, q), envir = .wrds_owner_totals, inherits = FALSE)
  found <- lapply(as.character(quarters), function(q) {
    now <- get_q(q)
    if (is.null(now)) return(NULL)
    d <- as.Date(q)
    past <- do.call(rbind, lapply(-4:-1, function(k) {
      p <- get_q(.wrds_shift_quarter(d, k))
      if (!is.null(p)) cbind(p, last_seen = .wrds_shift_quarter(d, k))
    }))
    if (is.null(past)) return(NULL)
    big <- past[past$share >= 0.01 & past$stocks >= 100L & !past$manager_number %in% now$manager_number, ]
    if (!nrow(big)) return(NULL)
    big <- big[order(big$manager_number, -as.integer(big$last_seen)), ]
    peak <- tapply(big$share, big$manager_number, max)
    big <- big[!duplicated(big$manager_number), ]
    later <- lapply(1:4, function(k) get_q(.wrds_shift_quarter(d, k)))
    known <- !vapply(later, is.null, logical(1L))
    back <- big$manager_number %in% unlist(lapply(later[known], `[[`, "manager_number"))
    # A quarter near the end has too few later quarters to say "no".
    status <- ifelse(back, "yes", ifelse(all(known), "no", "too soon to know"))
    tibble::tibble(quarter = d, manager_number = big$manager_number, manager_name = big$manager_name,
      percent_before = round(100 * as.numeric(peak[as.character(big$manager_number)]), 1),
      stocks_before = big$stocks, last_seen = as.Date(big$last_seen), came_back = status)
  })
  found <- found[!vapply(found, is.null, logical(1L))]
  if (!length(found)) {
    return(tibble::tibble(quarter = as.Date(character()), manager_number = numeric(), manager_name = character(),
      percent_before = numeric(), stocks_before = integer(), last_seen = as.Date(character()), came_back = character()))
  }
  out <- do.call(rbind, found)
  out[order(out$quarter, -out$percent_before), ]
}

# Used by get_owners() and the 13F steps. Never stops them.
# Turn off with options(wrds.check_owners = FALSE).
.wrds_warn_missing_owners <- function(con, quarters, vintage = "first") {
  if (!isTRUE(getOption("wrds.check_owners", TRUE))) return(invisible())
  # s34 quarter ends only.
  quarters <- sort(unique(as.Date(quarters)))
  quarters <- quarters[!is.na(quarters) & quarters == .wrds_owner_quarter(quarters)]
  if (!length(quarters)) return(invisible())
  .wrds_warn_known_gaps(quarters)
  gone <- tryCatch(.wrds_missing_owners(con, quarters, vintage), error = function(e) {
    message("Could not check for missing owners: ", conditionMessage(e))
    NULL
  })
  if (is.null(gone) || !nrow(gone)) return(invisible())
  lines <- paste0("  ", gone$quarter, ": ", gone$manager_name, " (", gone$percent_before, "% of all shares reported). ",
    "Came back later: ", gone$came_back)
  # Newest first, so a problem in current data is not hidden.
  order_by <- order(-as.integer(gone$quarter), -gone$percent_before)
  lines <- lines[order_by]
  more <- if (length(lines) > 5L) paste0("\n  and ", length(lines) - 5L, " more") else ""
  warning("Large owners with no holdings at all in this quarter:\n", paste(utils::head(lines, 5L), collapse = "\n"), more,
    "\nThe data may be missing, or the owner may have closed or merged.\nOwnership totals may be too low. ",
    "Details: missing_owners(\"", as.character(max(gone$quarter)), "\")", call. = FALSE)
  invisible(gone)
}

# Quarters where Thomson reports fewer shares than FactSet. Checked on five large stocks,
# 2009 to 2025, on December 2, 2026. See guides/wrds-guidance/data-problems.md.
.wrds_known_gaps <- data.frame(
  quarter = as.Date(c("2010-03-31", "2010-06-30", "2016-09-30", "2017-06-30", "2017-09-30")),
  found = c("about 91%", "about 90%", "95-96%", "95-96%", "95-96%"))

.wrds_warn_known_gaps <- function(quarters) {
  if (!isTRUE(getOption("wrds.check_owners", TRUE))) return(invisible())
  hit <- .wrds_known_gaps[.wrds_known_gaps$quarter %in% as.Date(quarters), ]
  if (!nrow(hit)) return(invisible())
  warning("Thomson's 13F data are known to be incomplete in this period. Shares found, compared with FactSet:\n",
    paste0("  ", hit$quarter, ": ", hit$found, collapse = "\n"),
    "\nOwnership will look too low. Use another quarter, or check the result against FactSet.", call. = FALSE)
  invisible(hit)
}
