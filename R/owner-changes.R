# Who sold, who stayed and who arrived between two quarters.
#
#   owner_changes(13134, "2015-12-31", "2016-03-31")
#   portfolio_size(managers)     how many positions each owner had in all

# One row per stock and manager. Shares use today's split-adjusted count.
# `panel`: rows saved from owner_panel(), so nothing is pulled again.
owner_changes <- function(permno, before, after, label = NULL, con = wrds_start(reference = FALSE), panel = NULL) {
  permno <- as.integer(permno)
  before <- rep_len(as.Date(before), length(permno)); after <- rep_len(as.Date(after), length(permno))
  if (!length(permno) || anyNA(permno) || anyNA(before) || anyNA(after)) stop("Give a PERMNO and two dates for each row.", call. = FALSE)
  if (any(before >= after)) stop("The first date must come before the second.", call. = FALSE)
  label <- if (is.null(label)) as.character(seq_along(permno)) else as.character(label)
  if (anyDuplicated(label)) stop("Each label must be different.", call. = FALSE)
  days <- list(before = before, after = after)
  if (any(unlist(lapply(days, function(x) x != qend(x))))) stop("Use the last day of a quarter.", call. = FALSE)
  if (!is.null(panel)) .ownership_require_columns(panel, c("permno", "rdate", "mgrno", "mgrname", "shares_adj"), "Panel")
  got <- lapply(days, function(x) {
    if (!is.null(panel)) {
      h <- dplyr::inner_join(tibble::tibble(label, permno, rdate = x), panel[c("permno", "rdate", "mgrno", "mgrname", "shares_adj")],
                             by = c("permno", "rdate"), relationship = "many-to-many")
      names(h)[3:5] <- c("report_date", "manager_number", "manager_name")
      return(h)
    }
    h <- get_owners(x, permno, as.character(permno), con = con)
    h$label <- label[h$input_index]; h$permno <- permno[h$input_index]
    h$report_date <- x[h$input_index]
    h
  })
  if (is.null(panel)) {
    keys <- unique(rbind(got$before[c("permno", "file_date")], got$after[c("permno", "file_date")]))
    # Vendor shares are split-adjusted to the file date, so use that month's factor.
    keys$factor <- split_factor(keys$permno, keys$file_date, con)
    got <- lapply(got, function(h) {
      f <- keys$factor[match(paste(h$permno, h$file_date), paste(keys$permno, keys$file_date))]
      h$shares_adj <- h$shares * f
      h[!is.na(h$shares_adj), ]
    })
  }
  missing <- lapply(got, function(h) setdiff(label, h$label))
  if (length(unlist(missing))) warning("No owners found for: ", paste(unique(unlist(missing)), collapse = ", "), ".", call. = FALSE)
  name <- rbind(got$after[c("manager_number", "manager_name")], got$before[c("manager_number", "manager_name")])
  cmp <- compare_owner_snapshots(got$before, got$after, "manager_number", "shares_adj", by = "label")
  x <- cmp$positions
  at <- match(x$label, label)
  first_name <- function(h) h$manager_name[match(paste(x$label, x$holder_id), paste(h$label, h$manager_number))]
  out <- tibble::tibble(label = x$label, permno = permno[at], manager_number = as.integer(x$holder_id),
    manager_name = dplyr::coalesce(first_name(got$after), first_name(got$before)),
    name_before = first_name(got$before), name_after = first_name(got$after),
    before = before[at], after = after[at],
    role = tolower(x$flow_type), shares_before = x$shares_before, shares_after = x$shares_after,
    entry = ifelse(role == "entrant", shares_after, 0), exit = ifelse(role == "exiter", shares_before, 0),
    added = ifelse(role == "stayer", pmax(shares_after - shares_before, 0), 0),
    trimmed = ifelse(role == "stayer", pmax(shares_before - shares_after, 0), 0))
  attr(out, "summary") <- cmp$summary
  attr(out, "no_owners") <- missing
  out
}

# CRSP's split factor on the last trading day up to a date (at most ten days back).
# Multiply shares by it to compare share counts from different dates.
split_factor <- function(permno, date, con = wrds_start(reference = FALSE)) {
  if (!length(permno)) return(numeric())
  date <- rep_len(as.Date(date), length(permno))
  values <- glue::glue_sql("({seq_along(permno)}::integer, {as.integer(permno)}::integer, {as.Date(date)}::date)", .con = con)
  x <- .owner_query(con, glue::glue_sql("
    WITH k(i, permno, d) AS (VALUES {DBI::SQL(paste(values, collapse = ', '))})
    SELECT k.i, p.f FROM k LEFT JOIN LATERAL (
      SELECT dlycumfacshr AS f FROM {DBI::SQL(.crsp_schema())}.dsf_v2 s
      WHERE s.permno = k.permno AND s.dlycaldt BETWEEN k.d - 10 AND k.d AND dlycumfacshr > 0
      ORDER BY dlycaldt DESC LIMIT 1) p ON TRUE", .con = con))
  as.numeric(x$f[match(seq_along(permno), x$i)])
}

# Every CUSIP a stock has used (8 characters), with the first and last day of each.
cusip_history <- function(permno, con = wrds_start(reference = FALSE)) {
  permno <- unique(as.integer(permno)); permno <- permno[!is.na(permno)]
  if (!length(permno)) return(tibble::tibble(permno = integer(), cusip8 = character(), start = as.Date(character()), end = as.Date(character())))
  x <- .owner_query(con, glue::glue_sql("
    SELECT permno::integer, cusip AS cusip8, min(namedt) AS start, max(nameenddt) AS end
    FROM {DBI::SQL(.crsp_schema())}.stocknames_v2 WHERE permno IN ({permno*}) AND length(cusip) = 8
    GROUP BY 1, 2 ORDER BY 1, 3", .con = con))
  tibble::as_tibble(x)
}

# Positions (different CUSIPs) in each manager's whole 13F portfolio. `managers` has
# mgrno and rdate; a `group` column adds managers together and counts a stock once.
portfolio_size <- function(managers, con = wrds_start(reference = FALSE)) {
  .ownership_require_columns(managers, c("mgrno", "rdate"), "Managers")
  if (!"group" %in% names(managers)) managers$group <- as.character(managers$mgrno)
  m <- unique(data.frame(group = as.character(managers$group), mgrno = as.integer(managers$mgrno), rdate = as.Date(managers$rdate)))
  if (anyNA(m)) stop("Every row needs a manager, a quarter and a group.", call. = FALSE)
  out <- lapply(split(m, m$rdate), function(k) {
    values <- glue::glue_sql("({k$group}::text, {k$mgrno}::integer)", .con = con)
    r <- .owner_query(con, glue::glue_sql("
      WITH k(grp, mgrno) AS (VALUES {DBI::SQL(paste(values, collapse = ', '))}),
      v AS (SELECT DISTINCT ON (mgrno) mgrno, fdate FROM tfn.s34type1 WHERE rdate = {k$rdate[1]} ORDER BY mgrno, fdate)
      SELECT k.grp AS group, count(DISTINCT h.cusip)::integer AS positions, count(DISTINCT k.mgrno)::integer AS managers
      FROM k JOIN v USING (mgrno) JOIN tfn.s34type3 h ON h.mgrno = v.mgrno AND h.fdate = v.fdate AND h.shares > 0
      GROUP BY 1", .con = con))
    r$rdate <- rep(k$rdate[1], nrow(r))
    r
  })
  tibble::as_tibble(do.call(rbind, unname(out)))[c("group", "rdate", "positions", "managers")]
}
