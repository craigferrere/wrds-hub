# Owners of many stocks over many quarters.
#
#   panel <- owner_panel(c(13134, 13134), c("2015-12-31", "2016-03-31"))
#   moves <- owner_changes(13134, "2015-12-31", "2016-03-31", panel = panel)
#   top_owner_turnover(moves)          how much the largest owners changed

# CRSP stock IDs (PERMNOs) for CUSIPs on a date. A CUSIP in use that day comes first,
# then the closest earlier or later one, then the ticker in use that day.
# us_common: ordinary shares of a US company (CRSP's old share codes 10 and 11, so no REITs).
match_permno <- function(cusip, date, ticker = NULL, con = wrds_start(reference = FALSE)) {
  six <- substr(toupper(trimws(as.character(cusip))), 1L, 6L)
  six[nchar(six) < 6L] <- NA_character_
  date <- rep_len(as.Date(date), length(six))
  ticker <- if (is.null(ticker)) rep(NA_character_, length(six)) else toupper(trimws(as.character(ticker)))
  if (length(ticker) != length(six)) stop("Give one ticker for each CUSIP.", call. = FALSE)
  if (!length(six)) return(tibble::tibble(cusip6 = character(), date = date, permno = integer(), stocks = integer(), matched_by = character(), us_common = logical()))
  if (anyNA(date)) stop("Give a date for each CUSIP.", call. = FALSE)
  names_for <- function(where) .owner_query(con, glue::glue_sql("
    SELECT permno::integer, cusip, hdrcusip, upper(ticker) AS ticker, namedt, nameenddt, sharetype, securitytype, securitysubtype, issuertype, usincflg
    FROM {DBI::SQL(.crsp_schema())}.stocknames_v2 WHERE {DBI::SQL(where)}", .con = con))
  best <- function(i, k, by) {
    if (!nrow(k)) return(list(permno = NA_integer_, stocks = 0L, matched_by = NA_character_, us_common = NA))
    gap <- pmax(as.numeric(as.Date(k$namedt) - date[i]), as.numeric(date[i] - as.Date(k$nameenddt)), 0)
    common <- !is.na(k$securitysubtype) & k$securitysubtype == "COM"
    o <- order(gap > 0, !common, gap, k$permno)[1L]
    list(permno = as.integer(k$permno[o]), stocks = length(unique(k$permno)),
         matched_by = paste0(by, if (gap[o] > 0) " (other date)"),
         us_common = k$sharetype[o] %in% "NS" && k$securitytype[o] %in% "EQTY" && common[o] &&
           k$issuertype[o] %in% c("CORP", "ACOR") && k$usincflg[o] %in% "Y")
  }
  u <- unique(six[!is.na(six)])
  k <- if (length(u)) names_for(glue::glue_sql("left(cusip, 6) IN ({u*}) OR left(hdrcusip, 6) IN ({u*})", .con = con)) else NULL
  by_old <- if (is.null(k)) list() else split(k, substr(k$cusip, 1L, 6L))
  by_header <- if (is.null(k)) list() else split(k, substr(k$hdrcusip, 1L, 6L))
  got <- lapply(seq_along(six), function(i) {
    if (is.na(six[i])) return(best(i, data.frame(), ""))
    h <- unique(rbind(by_old[[six[i]]], by_header[[six[i]]]))
    best(i, if (is.null(h)) data.frame() else h, "cusip")
  })
  left <- which(vapply(got, function(g) is.na(g$permno), NA) & !is.na(ticker) & nzchar(ticker))
  if (length(left)) {
    t <- names_for(glue::glue_sql("upper(ticker) IN ({unique(ticker[left])*})", .con = con))
    for (i in left) {
      k <- t[t$ticker == ticker[i] & as.Date(t$namedt) <= date[i] & as.Date(t$nameenddt) >= date[i], ]
      got[[i]] <- best(i, k, "ticker")
    }
  }
  tibble::tibble(cusip6 = six, date = date, permno = vapply(got, `[[`, 1L, "permno"),
                 stocks = vapply(got, `[[`, 1L, "stocks"), matched_by = vapply(got, `[[`, "", "matched_by"),
                 us_common = vapply(got, `[[`, NA, "us_common"))
}

# One row per manager, stock and quarter, from each manager's first report of the quarter.
# shares_adj uses today's split-adjusted count. `shares_out` is CRSP's count that quarter-end.
# other_cusips: extra CUSIPs LSEG used for a stock (permno, cusip8, start, end).
# attr "stocks": one row per stock and quarter. `listed` is FALSE once the stock stopped trading.
# `thin` is TRUE when a quarter has under a quarter of the stock's usual number of owners.
owner_panel <- function(permno, date, con = wrds_start(reference = FALSE), other_cusips = NULL) {
  permno <- as.integer(permno); date <- rep_len(as.Date(date), length(permno))
  if (!length(permno) || anyNA(permno) || anyNA(date)) stop("Give a PERMNO and a date for each row.", call. = FALSE)
  if (any(date != qend(date))) stop("Use the last day of a quarter.", call. = FALSE)
  want <- unique(data.frame(permno = permno, rdate = date))
  cusips <- cusip_history(want$permno, con)
  last_day <- tapply(as.Date(cusips$end), cusips$permno, max)
  if (!is.null(other_cusips)) {
    .ownership_require_columns(other_cusips, c("permno", "cusip8", "start", "end"), "Other CUSIPs")
    cusips <- rbind(as.data.frame(cusips)[c("permno", "cusip8", "start", "end")], as.data.frame(other_cusips)[c("permno", "cusip8", "start", "end")])
  }
  months <- .panel_months(sort(unique(want$permno)), min(want$rdate) - 45L, max(want$rdate) + 200L, con)
  one <- function(k) {
    day <- k$rdate[1L]
    k <- merge(k, cusips, by = "permno")
    # A CUSIP once shared by two stocks goes to the one using it closest to this quarter.
    far <- pmax(as.numeric(k$start - day), as.numeric(day - k$end), 0)
    k <- k[order(far), ]; k <- k[!duplicated(k$cusip8), ]
    if (!nrow(k)) return(NULL)
    h <- .owner_query(con, glue::glue_sql("
      WITH v AS (SELECT DISTINCT ON (mgrno) mgrno, mgrname, fdate FROM tr_13f.s34type1
                 WHERE rdate = {day} AND fdate IS NOT NULL ORDER BY mgrno, fdate, mgrname NULLS LAST)
      SELECT v.mgrno::integer, v.mgrname, v.fdate, h.cusip AS cusip8, sum(h.shares) AS shares
      FROM tr_13f.s34type3 h JOIN v ON v.mgrno = h.mgrno AND v.fdate = h.fdate
      WHERE h.cusip IN ({k$cusip8*}) AND h.fdate IN (SELECT DISTINCT fdate FROM v) AND h.shares > 0
      GROUP BY 1, 2, 3, 4", .con = con))
    if (!nrow(h)) return(NULL)
    h$permno <- k$permno[match(h$cusip8, k$cusip8)]; h$rdate <- day
    h
  }
  got <- dplyr::bind_rows(lapply(split(want, want$rdate), one))
  if (!nrow(got)) stop("No owners found.", call. = FALSE)
  # Vendor shares are split-adjusted to the file date, so use that month's factor.
  got$fdate <- as.Date(got$fdate)
  keys <- unique(got[c("permno", "fdate")])
  keys$factor <- .panel_at(months, keys$permno, keys$fdate, "factor")
  got$factor <- keys$factor[match(paste(got$permno, got$fdate), paste(keys$permno, keys$fdate))]
  bad <- sum(is.na(got$factor))
  if (bad) warning(bad, " holdings dropped: CRSP has no split factor.", call. = FALSE)
  got <- got[!is.na(got$factor), ]
  out <- dplyr::summarise(dplyr::group_by(got, permno, rdate, mgrno),
    mgrname = dplyr::first(mgrname), fdate = min(fdate), shares_adj = sum(as.numeric(shares) * factor), .groups = "drop")
  want$shares_out <- .panel_at(months, want$permno, want$rdate, "shares_out", same_quarter = TRUE)
  want$market_value <- .panel_at(months, want$permno, want$rdate, "market_value", same_quarter = TRUE)
  out <- dplyr::left_join(out, want, by = c("permno", "rdate"))
  held <- paste(want$permno, want$rdate) %in% paste(out$permno, out$rdate)
  stocks <- dplyr::summarise(dplyr::group_by(out, permno, rdate), owners = dplyr::n(), shares_held = sum(shares_adj), .groups = "drop")
  stocks <- dplyr::left_join(tibble::as_tibble(want), stocks, by = c("permno", "rdate"))
  stocks$owned <- stocks$shares_held / stocks$shares_out
  # Three days allow for a quarter that ends on a weekend.
  stocks$listed <- as.vector(last_day[as.character(stocks$permno)] >= as.numeric(stocks$rdate) - 3)
  usual <- tapply(ifelse(stocks$listed, stocks$owners, NA), stocks$permno, stats::median, na.rm = TRUE)
  stocks$thin <- is.na(stocks$owners) | stocks$owners < .25 * as.vector(usual[as.character(stocks$permno)])
  attr(out, "stocks") <- stocks
  if (any(!held)) message(sum(!held), " of ", nrow(want), " stock-quarters have no owners. See attr(result, \"stocks\").")
  out
}

# Month-end split factor, shares outstanding and market value (in millions).
.panel_months <- function(permno, from, to, con) {
  x <- .owner_query(con, glue::glue_sql("
    SELECT permno::integer, mthcaldt AS date, mthcumfacshr AS factor, shrout * mthcumfacshr * 1000 AS shares_out, mthcap / 1000 AS market_value
    FROM {DBI::SQL(.crsp_schema())}.msf_v2 WHERE permno IN ({permno*}) AND mthcaldt BETWEEN {from} AND {to} AND mthcumfacshr > 0
    ORDER BY 1, 2", .con = con))
  x$date <- as.Date(x$date)
  x
}

# The value for the latest month at or before each date (`same_quarter`: only the quarter's last month).
.panel_at <- function(months, permno, date, column, same_quarter = FALSE) {
  groups <- split(seq_len(nrow(months)), months$permno)
  mapply(function(p, d) {
    r <- groups[[as.character(p)]]
    if (is.null(r)) return(NA_real_)
    r <- r[qend(months$date[r]) <= qend(d)]
    if (!length(r)) return(NA_real_)
    r <- r[length(r)]
    if (same_quarter && format(months$date[r], "%Y-%m") != format(qend(d), "%Y-%m")) return(NA_real_)
    as.numeric(months[[column]][r])
  }, permno, as.list(as.Date(date)))
}

# How much the k largest owners changed, for each label in owner_changes().
# jaccard: share of the combined top-k list that is not on both lists (0 same, 1 all new).
# cosine:  compares what every owner on either list held before and after. 0 means the same
#          proportions; 1 means the owners before hold nothing after.
top_owner_turnover <- function(changes, k = c(5L, 10L, 20L)) {
  .ownership_require_columns(changes, c("label", "manager_number", "shares_before", "shares_after"), "Owner changes")
  one <- function(h, k) {
    top <- function(s) { o <- order(-s, h$manager_number); o <- o[s[o] > 0]; head(o, k) }
    a <- top(h$shares_before); b <- top(h$shares_after)
    if (!length(a) || !length(b)) return(c(NA, NA, length(a), length(b)))
    both <- intersect(a, b)
    either <- union(a, b); wa <- h$shares_before[either]; wb <- h$shares_after[either]
    c(1 - length(both) / length(either), 1 - sum(wa * wb) / sqrt(sum(wa^2) * sum(wb^2)), length(a), length(b))
  }
  groups <- split(changes[c("manager_number", "shares_before", "shares_after")], factor(changes$label, unique(changes$label)))
  dplyr::bind_rows(lapply(k, function(n) {
    v <- vapply(groups, one, numeric(4L), k = n)
    tibble::tibble(label = names(groups), k = as.integer(n), jaccard = v[1L, ], cosine = v[2L, ],
                   n_before = as.integer(v[3L, ]), n_after = as.integer(v[4L, ]))
  }))
}

# Did each manager file a 13F for the quarter? Without one, no holdings does not mean it sold.
filed_13f <- function(manager_number, date, con = wrds_start(reference = FALSE)) {
  manager_number <- as.integer(manager_number); date <- rep_len(as.Date(date), length(manager_number))
  if (!length(manager_number)) return(logical())
  if (anyNA(date) || any(date != qend(date))) stop("Use the last day of a quarter.", call. = FALSE)
  f <- .owner_query(con, glue::glue_sql("SELECT DISTINCT mgrno::integer, rdate FROM tr_13f.s34type1
    WHERE rdate IN ({unique(date)*}) AND fdate IS NOT NULL", .con = con))
  paste(manager_number, date) %in% paste(f$mgrno, as.Date(f$rdate))
}

# 0 means everyone has the same amount; near 1 means one holds nearly everything.
gini <- function(x) {
  x <- sort(as.numeric(x[!is.na(x)]))
  if (!length(x) || any(x < 0) || sum(x) == 0) return(NA_real_)
  n <- length(x)
  2 * sum(seq_len(n) * x) / (n * sum(x)) - (n + 1) / n
}
