# Company search shared by get_identifiers() and pick_company().

# Same cleaner as normalize_company_name(), with "" instead of NA.
.wrds_id_clean <- function(x) {
  x <- normalize_company_name(x)
  x[is.na(x)] <- ""
  x
}

# Words used to search WRDS. Compustat may abbreviate legal endings, so they are
# dropped from the search unless nothing else is left.
.wrds_search_words <- function(query) {
  words <- strsplit(trimws(gsub("[^[:alnum:]]+", " ", gsub("['’.]", "", tolower(query)))), " +")[[1L]]
  words <- words[nzchar(words)]
  main <- setdiff(words, c("inc", "incorporated", "corp", "corporation", "co", "company", "limited",
                           "ltd", "llc", "llp", "lp", "plc", "holdings", "holding", "group", "the", "and"))
  if (length(main)) main else words
}

# Grade how well each company name fits the query.
.wrds_name_score <- function(query, name) {
  q <- .wrds_id_clean(query)
  n <- .wrds_id_clean(name)
  words <- strsplit(q, " ", fixed = TRUE)[[1L]]
  if (!length(words)) return(data.frame(score = rep(0, length(n)), why = rep("", length(n))))
  # Every word of the query must appear. `test` decides what counts.
  all_words <- function(test) Reduce(`&`, lapply(words, test))
  whole <- all_words(function(w) grepl(paste0(" ", w, " "), paste0(" ", n, " "), fixed = TRUE))
  front <- all_words(function(w) grepl(paste0(" ", w), paste0(" ", n), fixed = TRUE))
  inside <- all_words(function(w) grepl(w, n, fixed = TRUE))
  # Spelling: compare with the whole name and with its first few words.
  lead <- vapply(strsplit(n, " ", fixed = TRUE),
                 function(p) paste(utils::head(p, length(words)), collapse = " "), character(1))
  alike <- function(x) 1 - as.numeric(utils::adist(q, x)) / pmax(nchar(q), nchar(x), 1L)
  similar <- pmax(alike(n), alike(lead))
  score <- ifelse(n == q, 100, ifelse(startsWith(n, paste0(q, " ")), 90, ifelse(whole, 80,
    ifelse(similar >= 0.8, 75, ifelse(front, 70, ifelse(inside, 50, 60 * pmax(similar, 0)))))))
  why <- ifelse(n == q, "same name", ifelse(startsWith(n, paste0(q, " ")), "name starts with this",
    ifelse(whole, "name contains this", ifelse(similar >= 0.8, "similar spelling",
      ifelse(front | inside, "part of a word", "weak match")))))
  data.frame(score = ifelse(nzchar(n), score, 0), why = ifelse(nzchar(n), why, ""))
}

# Tickers with a share class may be typed BRK-B, BRK/B or BRK B.
.wrds_ticker <- function(query) sub("^([A-Z]{1,5})[-/ ]([A-Z])$", "\\1.\\2", toupper(trimws(query)))

# Which rows match the query as an identifier? Returns a label, or NA.
.wrds_id_exact <- function(hits, query) {
  q <- toupper(trimws(query))
  label <- rep(NA_character_, nrow(hits))
  for (field in c("gvkey", "permno", "cik", "cusip", "isin")) {
    v <- toupper(trimws(as.character(hits[[field]])))
    same <- v == q
    if (field %in% c("gvkey", "permno", "cik") && grepl("^[0-9]+$", q))
      same <- same | sub("^0+", "", v) == sub("^0+", "", q)
    if (field == "cusip" && grepl("^[A-Z0-9*@#]{6,9}$", q) && grepl("[0-9]", q)) {
      if (nchar(q) %in% c(6L, 8L)) same <- same | substr(v, 1L, nchar(q)) == q
      if (nchar(q) == 9L) same <- same | v == substr(q, 1L, 8L)
    }
    label[which(same & is.na(label))] <- paste(toupper(field), "match")
  }
  label
}

# One row per company, best first. `size` is optional: candidate_id and peak_cap
# (largest market value ever reached, in thousands of dollars).
.wrds_id_candidates <- function(frames, query, max_candidates, size = NULL) {
  empty <- tibble::tibble(candidate_id = character(), company_name = character(),
    gvkey = character(), permno = character(), match_score = numeric(), match_evidence = character())
  hits <- dplyr::bind_rows(lapply(frames, function(x) {
    if (!nrow(x)) return(NULL)
    for (field in intersect(names(x), c("gvkey", "permno", "cik", "ticker", "cusip", "isin")))
      x[[field]] <- as.character(x[[field]])
    x
  }))
  if (!nrow(hits)) return(empty)
  for (field in c("gvkey", "permno", "cik", "ticker", "cusip", "isin", "conm", "conml", "comnam"))
    if (!field %in% names(hits)) hits[[field]] <- NA_character_
  hits$company_name <- dplyr::coalesce(hits$conm, hits$comnam)
  hits$candidate_id <- ifelse(!is.na(hits$gvkey) & nzchar(hits$gvkey),
    paste0("gvkey:", hits$gvkey), paste0("permno:", hits$permno))
  short <- .wrds_name_score(query, hits$company_name)
  long <- .wrds_name_score(query, hits$conml)
  use_long <- long$score > short$score
  hits$name_score <- ifelse(use_long, long$score, short$score)
  hits$name_why <- ifelse(use_long, long$why, short$why)
  hits$id_why <- .wrds_id_exact(hits, query)
  hits$ticker_hit <- !is.na(hits$ticker) & toupper(trimws(hits$ticker)) == .wrds_ticker(query)
  # Only the Compustat security table says whether a ticker is in use today.
  hits$ticker_now <- if ("secstat" %in% names(hits)) hits$ticker_hit & hits$secstat %in% "A" else FALSE

  # A stock already listed under its company is not a second candidate.
  linked <- hits$permno[!is.na(hits$gvkey) & !is.na(hits$permno)]
  hits <- hits[!is.na(hits$gvkey) | !hits$permno %in% linked, ]

  rows <- hits |>
    dplyr::group_by(candidate_id) |>
    dplyr::summarise(
      company_name = dplyr::coalesce(company_name[which.max(name_score)],
                                     dplyr::first(company_name, na_rm = TRUE)),
      gvkey = dplyr::first(gvkey, na_rm = TRUE), permno = dplyr::first(permno, na_rm = TRUE),
      id_label = dplyr::first(id_why, na_rm = TRUE), by_ticker = any(ticker_hit), now = any(ticker_now),
      best = max(name_score), why = name_why[which.max(name_score)], .groups = "drop")
  # Order: identifier, ticker in use today, then name or former ticker.
  rows$match_score <- ifelse(!is.na(rows$id_label), 200, ifelse(rows$now, 150,
    pmax(rows$best, ifelse(rows$by_ticker, 90, 0)) + ifelse(rows$by_ticker & rows$best >= 90, 15, 0)))
  rows$match_evidence <- ifelse(!is.na(rows$id_label), rows$id_label,
    ifelse(rows$now, "ticker match", ifelse(!rows$by_ticker, rows$why,
      ifelse(rows$best >= 90, paste("former ticker;", rows$why), "former ticker"))))
  # Up to 20 points for size, so a large company outranks an obscure namesake.
  if (!is.null(size) && nrow(size)) {
    cap <- size$peak_cap[match(rows$candidate_id, size$candidate_id)] / 1000
    rows$match_score <- rows$match_score +
      ifelse(is.na(cap), 0, 20 * pmin(1, log10(pmax(cap, 0) + 1) / 6))
  }
  rows <- rows[order(-rows$match_score, nchar(rows$company_name), rows$candidate_id), ]
  utils::head(rows[c("candidate_id", "company_name", "gvkey", "permno",
                     "match_score", "match_evidence")], max_candidates)
}

# Search WRDS. `fetch(label, fun, cap)` runs a query and records problems.
.wrds_company_search <- function(con, query, fetch, as_of = NULL, gvkey = NULL, fuzzy = TRUE,
                                 sources = names(.wrds_id_registry()), max_rows = 10000L) {
  registry <- .wrds_id_registry()
  quote <- function(x) as.character(DBI::dbQuoteString(con, x))
  literal <- quote(toupper(trimws(query)))
  ticker <- quote(.wrds_ticker(query))
  words <- .wrds_search_words(query)
  if (!length(words)) stop("Query must contain a letter or number.", call. = FALSE)
  phrase <- paste(words, collapse = " ")
  plain <- function(field) paste0("translate(lower(", field, "), '''.', '')")
  name_where <- function(field) paste0("(", paste(vapply(words, function(w)
    paste0(plain(field), " LIKE ", quote(paste0("%", w, "%"))), character(1)), collapse = " AND "), ")")
  name_order <- function(field) paste0("(", plain(field), " ~ ", quote(paste0("^", phrase, "\\M")), ") DESC, (",
    plain(field), " ~ ", quote(paste0("\\m", phrase, "\\M")), ") DESC, length(", field, ")")
  # A CUSIP may be given as six, eight or nine characters.
  cusip_where <- function() {
    q <- toupper(trimws(query))
    if (!grepl("^[A-Z0-9*@#]{6,9}$", q) || !grepl("[0-9]", q)) return(paste("cusip =", literal))
    if (nchar(q) %in% c(6L, 8L)) paste0("left(cusip, ", nchar(q), ") = ", literal)
    else paste0("cusip IN (", literal, ", ", quote(substr(q, 1L, 8L)), ")")
  }
  search <- function(approximate = FALSE) {
    hits <- list()
    for (name in intersect(c("company", "global_company", "security", "global_security", "crsp_names"), sources)) {
      spec <- registry[[name]]
      is_header <- name %in% c("company", "global_company")
      is_crsp <- name == "crsp_names"
      if (approximate && !is_header && !is_crsp) next
      name_field <- if (is_header) "conm" else if (is_crsp) "issuernm" else NULL
      fields <- if (is_header) c("gvkey", "conm", "conml", "cik") else if (is_crsp)
        c("permno", "issuernm", "ticker", "cusip", "namedt", "nameenddt") else
        c("gvkey", "tic", "cusip", "isin", if (name == "security") "secstat")
      order <- if (!is.null(name_field)) name_order(name_field)
      if (approximate) {
        alike <- paste0("word_similarity(", quote(phrase), ", ", plain(name_field), ")")
        where <- paste(alike, "> 0.4")
        order <- paste(alike, "DESC, length(", name_field, ")")
      } else if (is_header) {
        where <- paste0(name_where("conm"), " OR ", name_where("conml"), " OR upper(gvkey) = ", literal,
                        " OR upper(cik) = ", literal)
        if (grepl("^[0-9]+$", trimws(query))) {
          number <- quote(sub("^0+", "", trimws(query)))
          where <- paste0(where, " OR ltrim(gvkey, '0') = ", number, " OR ltrim(cik, '0') = ", number)
        }
      } else if (is_crsp) {
        where <- paste0(name_where("issuernm"), " OR upper(ticker) = ", ticker, " OR ", cusip_where(),
                        " OR permno::text = ", literal)
      } else {
        where <- paste0("upper(tic) = ", ticker, " OR ", cusip_where(), " OR upper(isin) = ", literal)
      }
      if (!is.null(gvkey)) {
        if (is_crsp) next
        where <- .wrds_id_values(con, "gvkey", gvkey)
      }
      x <- fetch(paste0("discovery:", name, if (approximate) ":fuzzy" else ""),
        function() .wrds_id_fetch(con, spec$schema, spec$table, fields, where,
          as_of = if (is_crsp) as_of else NULL, start = spec$start, end = spec$end,
          limit = 201L, order = order), cap = 200L)
      names(x)[names(x) == "tic"] <- "ticker"
      names(x)[names(x) == "issuernm"] <- "comnam"
      hits[[name]] <- x
    }
    # Join CRSP hits to companies, so one company is not listed twice.
    crsp <- hits$crsp_names
    if (!is.null(crsp) && nrow(crsp)) {
      reverse <- fetch("discovery:reverse_ccm", function()
        wrds_link_ccm_history(con, permno = crsp$permno, as_of = as_of, max_rows = max_rows))
      if (nrow(reverse)) {
        reverse <- .wrds_links_valid_ccm(reverse)
        crsp$.row <- seq_len(nrow(crsp))
        mapped <- dplyr::left_join(crsp, unique(reverse[c("lpermno", "gvkey", "linkdt", "linkenddt")]),
          by = c("permno" = "lpermno"), relationship = "many-to-many")
        overlap <- (is.na(mapped$nameenddt) | is.na(mapped$linkdt) | mapped$nameenddt >= mapped$linkdt) &
                   (is.na(mapped$namedt) | is.na(mapped$linkenddt) | mapped$namedt <= mapped$linkenddt)
        mapped <- mapped[overlap, ]
        hits$crsp_names <- dplyr::bind_rows(mapped, crsp[!crsp$.row %in% mapped$.row, ])
      }
    }
    hits
  }
  discovery <- search()
  ranked <- .wrds_id_candidates(discovery, query, .Machine$integer.max)
  # Try similar spellings unless something already fits well.
  if (isTRUE(fuzzy) && is.null(gvkey) && !any(ranked$match_score >= 90)) {
    extra <- search(TRUE)
    for (name in names(extra)) discovery[[name]] <- dplyr::bind_rows(discovery[[name]], extra[[name]])
    ranked <- .wrds_id_candidates(discovery, query, .Machine$integer.max)
  }
  if (nrow(ranked) > 1L) {
    # Ask for market values of the leading matches only.
    lead <- utils::head(ranked, 150L)
    size <- fetch("ranking:market value", function() DBI::dbGetQuery(con, .wrds_size_sql(con, lead)))
    if (nrow(size)) ranked <- .wrds_id_candidates(discovery, query, .Machine$integer.max, size)
  }
  list(ranked = ranked, discovery = discovery)
}

.wrds_size_sql <- function(con, rows) {
  by_permno <- rows$permno[is.na(rows$gvkey)]
  paste0("SELECT 'gvkey:' || l.gvkey AS candidate_id, max(m.mthcap)::double precision AS peak_cap
    FROM crsp.ccmxpf_lnkhist l JOIN crsp.msf_v2 m ON m.permno = l.lpermno
     AND (l.linkdt IS NULL OR m.mthcaldt >= l.linkdt) AND (l.linkenddt IS NULL OR m.mthcaldt <= l.linkenddt)
    WHERE l.linktype IN ('LC', 'LU', 'LS') AND ", .wrds_id_values(con, "gvkey", rows$gvkey),
    " GROUP BY 1 UNION ALL SELECT 'permno:' || permno::text, max(mthcap)::double precision
    FROM crsp.msf_v2 WHERE ", .wrds_id_values(con, "permno", by_permno), " GROUP BY 1")
}

# Runs queries, keeps going after a failed source, and remembers what failed.
.wrds_fetcher <- function(max_rows) {
  # Starts with an empty row set so the columns exist even if nothing ran.
  log <- list(tibble::tibble(source = character(), status = character(),
                             rows = integer(), detail = character()))
  add <- function(source, status, rows = 0L, detail = "") {
    log[[length(log) + 1L]] <<- tibble::tibble(source = source, status = status, rows = rows, detail = detail)
  }
  list(
    add = add,
    log = function() dplyr::bind_rows(log),
    fetch = function(label, fun, cap = max_rows) tryCatch({
      x <- fun()
      truncated <- nrow(x) > cap
      if (truncated) x <- utils::head(x, cap)
      add(label, if (truncated) "truncated" else if (nrow(x)) "ok" else "no matches", nrow(x))
      x
    }, error = function(e) {
      add(label, "unavailable/error", 0L, conditionMessage(e))
      data.frame()
    }))
}
