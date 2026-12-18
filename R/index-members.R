# Which stocks were in an index on a date.
#
#   index_members("sp500", "2024-12-31")          every member
#   in_index(c("AAPL", "F"), "2024-12-31")        TRUE or FALSE for each stock
.wrds_index_list <- function() {
  russell <- c(russell1000 = "russell1000 = 'Y'", russell2000 = "russell2000 = 'Y'",
    russell3000 = "(russell1000 = 'Y' OR russell2000 = 'Y')", russell2500 = "russell2500 = 'Y'",
    russell_midcap = "russellmc = 'Y'", russell_top200 = "russellt200 = 'Y'")
  list(russell = russell,
    compustat = c(nasdaq100 = "000208", dow30 = "000005"),
    sp = c(sp100 = "000664", sp400 = "024248", sp600 = "030824", sp1500 = "031855"))
}

.wrds_index_names <- function() {
  x <- .wrds_index_list()
  c("sp500", names(x$russell), names(x$compustat), names(x$sp))
}

.wrds_index_check <- function(index) {
  index <- gsub("[ _&-]", "", tolower(index))
  known <- .wrds_index_names()
  hit <- match(index, gsub("_", "", known))
  if (!length(index) || anyNA(hit)) {
    stop("Unknown index: ", paste(index[is.na(hit)], collapse = ", "), ". Use ", paste(known, collapse = ", "), ".",
         call. = FALSE)
  }
  known[hit]
}

.wrds_index_date <- function(date) {
  date <- tryCatch(as.Date(date), error = function(e) stop("date must look like \"2024-12-31\".", call. = FALSE))
  if (length(date) != 1L || is.na(date)) stop("Give one date.", call. = FALSE)
  date
}

.wrds_index_query <- function(con, sql) DBI::dbGetQuery(con, sql)
.wrds_index_cache <- new.env()

index_members <- function(index, date, con = wrds_start(reference = FALSE)) {
  index <- unique(.wrds_index_check(index))
  date <- .wrds_index_date(date)
  rows <- lapply(index, function(i) .wrds_index_one(con, i, date))
  out <- tibble::as_tibble(do.call(rbind, rows))
  lost <- sum(is.na(out$permno))
  if (lost) warning(lost, " of ", nrow(out), " members could not be linked to a PERMNO.", call. = FALSE)
  attr(out, "source") <- paste(unique(out$source), collapse = "; ")
  out
}

.wrds_index_one <- function(con, index, date) {
  key <- paste(index, date)
  saved <- get0(key, envir = .wrds_index_cache, inherits = FALSE)
  if (!is.null(saved)) return(saved)
  list_ <- .wrds_index_list()
  stock <- getOption("wrds.crsp_stock", "crsp_q_stock")
  links <- getOption("wrds.crsp_ccm", "crsp_q_ccm")
  no_data <- function(...) stop(index, ": ", ..., call. = FALSE)
  # Names can end before the newest index date.
  names_join <- paste0("LEFT JOIN LATERAL (SELECT permco, cusip, ticker, issuernm FROM ", stock, ".stocknames_v2 n
    WHERE n.permno = m.permno AND n.namedt <= m.as_of ORDER BY n.namedt DESC LIMIT 1) n ON true")
  finish <- function(members, source) {
    out <- .wrds_index_query(con, paste0("WITH m AS (", members, ") SELECT m.as_of, m.permno, n.permco, n.cusip AS cusip8,
      n.ticker, coalesce(n.issuernm, m.name) AS company_name FROM m ", names_join))
    if (!nrow(out)) no_data("no members found on ", date, ".")
    out <- data.frame(index = index, date = date, as_of = as.Date(out$as_of), permno = as.integer(out$permno),
      permco = as.integer(out$permco), cusip8 = out$cusip8, ticker = out$ticker, company_name = out$company_name,
      source = source)
    out <- out[order(out$company_name, out$permno), ]
    out <- out[!duplicated(out[c("permno", "company_name")]), ]
    rownames(out) <- NULL
    assign(key, out, envir = .wrds_index_cache)
    out
  }
  q <- function(x) DBI::dbQuoteLiteral(con, as.character(x))
  if (index == "sp500") {
    table <- paste0(getOption("wrds.crsp_index", "crsp_q_indexes"), ".dsp500list_v2")
    span <- .wrds_index_query(con, paste0("SELECT min(mbrstartdt) AS first, max(mbrenddt) AS last FROM ", table))
    if (date < as.Date(span$first) || date > as.Date(span$last)) no_data("data run from ", span$first, " to ", span$last, ".")
    return(finish(paste0("SELECT permno, date ", q(date), " AS as_of, NULL::text AS name FROM ", table,
      " WHERE date ", q(date), " BETWEEN mbrstartdt AND mbrenddt"), paste("CRSP", table)))
  }
  if (index %in% names(list_$russell)) {
    table <- "ftse_russell_us.idx_holdings_us"
    span <- .wrds_index_query(con, paste0("SELECT max(date) AS day FROM ", table, " WHERE date <= date ", q(date)))
    day <- as.Date(span$day)
    # Russell lists are month-end.
    if (is.na(day) || date - day > 45) no_data("no month-end list within 45 days before ", date, ".")
    return(finish(paste0("SELECT n.permno, date ", q(day), " AS as_of, r.name FROM ", table, " r
      LEFT JOIN ", stock, ".stocknames_v2 n ON n.cusip = left(r.cusip, 8) AND n.namedt <= r.date
       AND (n.nameenddt >= r.date OR n.nameenddt = (SELECT max(nameenddt) FROM ", stock, ".stocknames_v2))
      WHERE r.date = ", q(day), " AND ", list_$russell[[index]]), paste("FTSE Russell", table)))
  }
  by_gvkey <- function(rows) paste0("SELECT DISTINCT l.lpermno AS permno, r.as_of, r.gvkey AS name FROM (", rows, ") r
    LEFT JOIN ", links, ".ccmxpf_lnkhist l ON l.gvkey = r.gvkey AND l.liid = r.iid AND l.linktype IN ('LU', 'LC')
     AND l.linkdt <= r.as_of AND (l.linkenddt IS NULL OR l.linkenddt >= r.as_of)")
  now <- function(code, all_dates) paste0("SELECT gvkey, iid, date ", q(date), " AS as_of FROM comp.idxcst_his WHERE gvkeyx = ", q(code),
    " AND \"from\" <= ", q(date), " AND (thru IS NULL OR thru >= ", q(date), ")")
  if (index %in% names(list_$compustat)) {
    return(finish(by_gvkey(now(list_$compustat[[index]])), "Compustat comp.idxcst_his"))
  }
  # S&P 100, 400, 600, 1500. WRDS has daily lists for 1990 to January 2, 2002, and today's list.
  # For the years between, only companies still in the index remain, so refuse.
  if (date >= as.Date("1990-01-02") && date <= as.Date("2002-01-02")) {
    keep <- switch(index, sp100 = "sph100 = '*'", sp400 = "sphmid = '400'", sp600 = "sphmid = '600'",
                   sp1500 = "sphmid IN ('400', '500', '600')")
    rows <- paste0("SELECT gvkey, iid, datadate AS as_of FROM comp.sec_spind WHERE ", keep, " AND datadate = (SELECT max(datadate)
      FROM comp.sec_spind WHERE datadate <= ", q(date), " AND datadate > date ", q(date), " - 10)")
    return(finish(by_gvkey(rows), "Compustat comp.sec_spind"))
  }
  if (date >= Sys.Date() - 7L) {
    return(finish(by_gvkey(now(list_$sp[[index]])), "Compustat comp.idxcst_his (today's members)"))
  }
  no_data("your WRDS account has this list only for 1990 to January 2, 2002, and for today. ",
    "For other years it keeps only today's members, which would leave out companies that dropped out. ",
    "Close substitutes: russell_top200 for the S&P 100, russell_midcap for the 400, russell2000 for the 600.")
}

# TRUE if any of the company's shares was in the index; NA if the ID was not found.
in_index <- function(ids, date, index = c("sp500", "russell1000", "russell2000"), id_type = "auto",
                     con = wrds_start(reference = FALSE)) {
  index <- unique(.wrds_index_check(index))
  if (is.data.frame(ids)) {
    if (!"permno" %in% names(ids)) stop("Use a table from pick_company(), or a list of IDs.", call. = FALSE)
    ids <- as.character(ids$permno)
    id_type <- "permno"
  }
  id_type <- match.arg(id_type, c("auto", "permno", "gvkey", "cusip6", "cusip8", "cusip9", "ticker"))
  if (is.numeric(ids)) ids <- ifelse(is.na(ids), NA, format(ids, scientific = FALSE, trim = TRUE))
  ids <- as.character(ids)
  n <- length(ids)
  if (!n || !length(date) %in% c(1L, n)) stop("Give at least one ID, and one date or one date per ID.", call. = FALSE)
  dates <- rep(tryCatch(as.Date(date), error = function(e) stop("date must look like \"2024-12-31\".", call. = FALSE)),
               length.out = n)
  type <- if (id_type == "auto") .wrds_price_type(ids) else rep(id_type, n)
  key <- toupper(trimws(ids))
  g <- which(type == "gvkey" & grepl("^[0-9]{1,6}$", key))
  key[g] <- sprintf("%06d", as.integer(key[g]))
  key[which(type == "cusip9")] <- substr(key[which(type == "cusip9")], 1L, 8L)
  ok <- !is.na(key) & !is.na(type) & !is.na(dates) & grepl("^[A-Z0-9*@#./ -]{1,10}$", key) &
    (!type %in% c("permno", "gvkey") | grepl("^[0-9]{1,9}$", key))
  out <- tibble::tibble(input_id = ids, date = dates, permnos = NA_character_)
  for (i in index) out[[i]] <- NA
  if (any(ok)) {
    input <- data.frame(idx = which(ok), kind = sub("cusip9", "cusip8", type[ok]), id = key[ok], d = dates[ok])
    found <- do.call(rbind, lapply(split(input, ceiling(seq_len(nrow(input)) / 300)), function(b) .wrds_index_query(con, .wrds_index_ids_sql(con, b))))
    for (d in as.character(unique(dates[ok]))) {
      at <- which(ok & as.character(dates) == d)
      for (i in index) {
        members <- .wrds_index_one(con, i, as.Date(d))$permno
        for (k in at) {
          mine <- found$permno[found$idx == k]
          if (length(mine)) out[[i]][k] <- any(mine %in% members)
        }
      }
    }
    for (k in which(ok)) {
      mine <- sort(unique(found$permno[found$idx == k]))
      if (length(mine)) out$permnos[k] <- paste(mine, collapse = ",")
    }
  }
  lost <- ids[is.na(out$permnos)]
  if (length(lost)) warning("Not found on that date: ", paste(utils::head(lost, 5L), collapse = ", "),
                            if (length(lost) > 5L) ", ...", call. = FALSE)
  out
}

.wrds_index_ids_sql <- function(con, b) {
  stock <- getOption("wrds.crsp_stock", "crsp_q_stock")
  values <- paste(glue::glue_sql("({b$idx}::integer, {b$kind}::text, {b$id}::text, {b$d}::date)", .con = con), collapse = ", ")
  DBI::SQL(paste0("WITH input(idx, kind, id, d) AS (VALUES ", values, ")
    SELECT DISTINCT i.idx, n.permno FROM input i JOIN ", stock, ".stocknames_v2 n
      ON n.namedt <= i.d AND (n.nameenddt >= i.d OR n.nameenddt = (SELECT max(nameenddt) FROM ", stock, ".stocknames_v2))
     AND ((i.kind = 'permno' AND n.permno::text = i.id) OR (i.kind = 'cusip8' AND n.cusip = i.id)
       OR (i.kind = 'cusip6' AND left(n.cusip, 6) = i.id) OR (i.kind = 'ticker' AND (n.ticker = i.id
         OR (i.id ~ '^[A-Z0-9]+[-. /][A-Z]$' AND n.ticker = left(i.id, length(i.id) - 2) AND n.shareclass = right(i.id, 1)))))
    UNION SELECT DISTINCT i.idx, l.lpermno FROM input i JOIN ", getOption("wrds.crsp_ccm", "crsp_q_ccm"), ".ccmxpf_lnkhist l
      ON i.kind = 'gvkey' AND l.gvkey = i.id AND l.linktype IN ('LC', 'LU', 'LS') AND l.lpermno > 0
     AND (l.linkdt IS NULL OR l.linkdt <= i.d) AND (l.linkenddt IS NULL OR l.linkenddt >= i.d)"))
}
