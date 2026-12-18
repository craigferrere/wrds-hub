# Search for a company, choose it from a numbered list, get one row back.
#
#   ford <- pick_company("Ford")
#   both <- pick_company(c("Ford", "Apple"))   # asks once per name
#   ford <- pick_company(gvkey = "004839")     # no question: use in saved scripts
pick_company <- function(query = NULL, gvkey = NULL, permno = NULL, choice = NULL, show = 10L,
                         con = wrds_start(reference = FALSE)) {
  given <- c(!is.null(query), !is.null(gvkey), !is.null(permno))
  if (sum(given) != 1L) {
    stop("Give one of: a name to search, gvkey = , or permno = .", call. = FALSE)
  }
  if (!is.null(gvkey)) {
    gvkey <- trimws(as.character(gvkey))
    if (!length(gvkey) || any(!grepl("^[0-9]{1,6}$", gvkey))) stop("gvkey must be up to six digits.", call. = FALSE)
    keys <- sprintf("%06d", as.integer(gvkey))
    rows <- .wrds_company_details(con, gvkey = keys)
    return(.wrds_picked(rows[match(keys, rows$gvkey), ], keys))
  }
  if (!is.null(permno)) {
    permno <- trimws(as.character(permno))
    if (!length(permno) || any(!grepl("^[0-9]{1,9}$", permno))) stop("permno must be a number.", call. = FALSE)
    rows <- .wrds_company_details(con, permno = permno)
    return(.wrds_picked(rows[match(permno, rows$permno), ], permno))
  }
  if (!is.character(query) || !length(query)) stop("Put the company name in quotes.", call. = FALSE)
  if (!is.null(choice) && length(choice) != length(query)) stop("Give one choice per name.", call. = FALSE)
  if (is.null(choice) && !.wrds_can_ask()) {
    stop("pick_company() needs someone to choose. In a script, use pick_company(gvkey = \"...\").", call. = FALSE)
  }
  picked <- lapply(seq_along(query), function(i) {
    row <- .wrds_pick_one(con, query[i], choice[i], as.integer(show))
    .wrds_picked(row, query[i])
  })
  result <- dplyr::bind_rows(picked)
  keys <- result$gvkey[!is.na(result$gvkey)]
  if (length(keys)) {
    keys <- paste0("\"", keys, "\"", collapse = ", ")
    cat("\nTo get this again without the question:\n  pick_company(gvkey = ",
        if (sum(!is.na(result$gvkey)) > 1L) paste0("c(", keys, ")") else keys, ")\n", sep = "")
  }
  result
}

.wrds_can_ask <- function() interactive()
.wrds_ask <- function(question) trimws(readline(question))

.wrds_pick_one <- function(con, query, choice, show) {
  if (is.na(query) || !nzchar(trimws(query))) return(NULL)
  repeat {
    fetcher <- .wrds_fetcher(10000L)
    ranked <- .wrds_company_search(con, query, fetcher$fetch)$ranked
    problems <- fetcher$log()
    problems <- unique(problems$source[problems$status == "unavailable/error"])
    if (length(problems)) warning("Some sources did not answer: ", paste(problems, collapse = ", "), call. = FALSE)
    if (!is.null(choice)) {
      if (is.na(choice) || choice < 1L || choice > nrow(ranked)) return(NULL)
      return(.wrds_with_details(con, ranked[choice, ]))
    }
    if (!nrow(ranked)) cat("\nNo company found for \"", query, "\".\n", sep = "")
    from <- 1L
    again <- FALSE
    repeat {
      to <- min(from + show - 1L, nrow(ranked))
      if (nrow(ranked) && from <= to) .wrds_show_choices(.wrds_with_details(con, ranked[from:to, ]), query, from)
      more <- to < nrow(ranked)
      answer <- .wrds_ask(paste0("Type a number", if (more) ", m for more", ", another name, or 0 to skip: "))
      if (answer %in% c("", "0")) return(NULL)
      if (tolower(answer) == "m" && more) {
        from <- to + 1L
        next
      }
      if (grepl("^[0-9]{1,4}$", answer)) {
        if (as.integer(answer) <= to) return(.wrds_with_details(con, ranked[as.integer(answer), ]))
        cat("Choose a number from 1 to ", to, ".\n", sep = "")
        from <- to + 1L - min(show, to)
        next
      }
      query <- answer
      again <- TRUE
      break
    }
    if (!again) return(NULL)
  }
}

.wrds_show_choices <- function(rows, query, from) {
  cat("\nCompanies matching \"", query, "\"\n", sep = "")
  text <- function(x) ifelse(is.na(x), "", x)
  table <- cbind(
    format(c("", seq(from, length.out = nrow(rows))), justify = "right"),
    format(c("Company", substr(text(rows$company_name), 1L, 38L))),
    format(c("Ticker", text(rows$ticker))),
    format(c("Status", text(rows$status))),
    format(c("GVKEY", text(rows$gvkey))),
    c("Why", text(rows$match_evidence)))
  cat(paste0(" ", apply(table, 1L, paste, collapse = "  ")), sep = "\n")
  cat("\n")
}

# Add details to ranked rows, keeping their order.
.wrds_with_details <- function(con, rows) {
  details <- .wrds_company_details(con, gvkey = stats::na.omit(rows$gvkey),
                                   permno = rows$permno[is.na(rows$gvkey)])
  key <- function(d) ifelse(!is.na(d$gvkey), paste0("gvkey:", d$gvkey), paste0("permno:", d$permno))
  at <- match(rows$candidate_id, key(details))
  found <- details[at, ]
  searched <- rows$company_name
  found$company_name <- dplyr::coalesce(found$company_name, searched)
  found$gvkey <- dplyr::coalesce(found$gvkey, rows$gvkey)
  found$permno <- dplyr::coalesce(found$permno, rows$permno)
  former <- !is.na(searched) & .wrds_id_clean(searched) != .wrds_id_clean(found$company_name)
  found$match_evidence <- paste0(rows$match_evidence, ifelse(former, paste0(" (as ", searched, ")"), ""))
  found
}

# Current facts by GVKEY, or by PERMNO for stocks Compustat does not cover.
# `permno` is the main listing; get_links() shows every share class.
.wrds_company_details <- function(con, gvkey = character(), permno = character()) {
  out <- tibble::tibble(company_name = character(), ticker = character(), status = character(),
    gvkey = character(), permno = character(), cusip6 = character(), cik = character())
  gvkey <- unique(as.character(gvkey))
  permno <- unique(as.character(permno))
  if (length(gvkey)) {
    keys <- .wrds_id_values(con, "gvkey", gvkey)
    x <- DBI::dbGetQuery(con, paste0(
      "WITH c AS (
         SELECT gvkey, conm, cik, costat, dldte, priusa, 1 AS pick FROM comp.company WHERE ", keys, "
         UNION ALL
         SELECT gvkey, conm, cik, costat, dldte, priusa, 2 FROM comp.g_company WHERE ", keys, "),
       one AS (SELECT DISTINCT ON (gvkey) * FROM c ORDER BY gvkey, pick),
       link AS (
         SELECT DISTINCT ON (gvkey) gvkey, lpermno FROM crsp.ccmxpf_lnkhist
         WHERE ", keys, " AND linktype IN ('LC', 'LU', 'LS') AND linkprim IN ('P', 'C') AND lpermno > 0
         ORDER BY gvkey, linkenddt DESC NULLS FIRST, linkprim DESC, linkdt DESC)
       SELECT one.gvkey, one.conm, one.cik, one.costat, one.dldte, s.tic, s.cusip, link.lpermno
       FROM one LEFT JOIN comp.security s ON s.gvkey = one.gvkey AND s.iid = one.priusa
       LEFT JOIN link ON link.gvkey = one.gvkey"))
    if (nrow(x)) out <- dplyr::bind_rows(out, tibble::tibble(company_name = x$conm, ticker = x$tic,
      status = ifelse(x$costat %in% "A", "active", ifelse(is.na(x$dldte), "inactive",
                      paste("ended", format(as.Date(x$dldte), "%Y")))),
      gvkey = x$gvkey, permno = as.character(x$lpermno), cusip6 = substr(x$cusip, 1L, 6L), cik = x$cik))
  }
  if (length(permno)) {
    x <- DBI::dbGetQuery(con, paste0(
      "SELECT DISTINCT ON (permno) permno, issuernm, ticker, cusip, securityenddt,
              securityenddt >= (SELECT max(nameenddt) FROM crsp.stocknames_v2) AS current
       FROM crsp.stocknames_v2 WHERE ", .wrds_id_values(con, "permno", permno),
      " ORDER BY permno, nameenddt DESC"))
    if (nrow(x)) {
      link <- .wrds_links_valid_ccm(wrds_link_ccm_history(con, permno = x$permno))
      link <- link[order(!is.na(link$linkenddt), -as.numeric(link$linkdt)), ]
      out <- dplyr::bind_rows(out, tibble::tibble(company_name = x$issuernm, ticker = x$ticker,
        status = ifelse(x$current, "active", paste("ended", format(as.Date(x$securityenddt), "%Y"))),
        gvkey = if (nrow(link)) link$gvkey[match(x$permno, link$lpermno)] else NA_character_,
        permno = as.character(x$permno), cusip6 = substr(x$cusip, 1L, 6L), cik = NA_character_))
    }
  }
  out
}

.wrds_picked <- function(row, asked) {
  fields <- c("company_name", "ticker", "status", "gvkey", "permno", "cusip6", "cik")
  if (is.null(row)) {
    row <- tibble::as_tibble(stats::setNames(rep(list(NA_character_), length(fields)), fields))
    row$status <- "skipped"
  } else {
    row <- tibble::as_tibble(row[fields])
    row$status[is.na(row$company_name)] <- "not found"
  }
  tibble::add_column(row, asked_for = asked, .before = 1L)
}
