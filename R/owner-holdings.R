# Everything one owner reported holding, across companies.
#
#   find_owner("Carl Icahn")                          SEC numbers that fit a name
#   owner_holdings("Carl Icahn", "2024-12-31")        asks if several fit
#   owner_holdings(921669, "2024-12-31")              by SEC number: use this in scripts
#
# An owner keeps one SEC number (CIK) at every company, so that number is followed, not LSEG's.

# SEC numbers of owners whose name holds every word asked for.
find_owner <- function(name, con = wrds_start(reference = FALSE)) {
  if (!is.character(name) || length(name) != 1L || is.na(name)) stop("Put one name in quotes.", call. = FALSE)
  words <- strsplit(trimws(gsub("[^A-Z0-9&]+", " ", gsub("[.']", "", toupper(name)))), " ", fixed = TRUE)[[1L]]
  words <- words[nchar(words) > 1L]
  if (!length(words)) stop("Put a name of at least two letters in quotes.", call. = FALSE)
  like <- DBI::SQL(paste(glue::glue_sql("replace(upper(regconame), '.', '') LIKE {paste0('%', words, '%')}", .con = con), collapse = " AND "))
  x <- .insider_query(con, glue::glue_sql("
    SELECT regcik AS owner_cik, upper(regconame) AS owner, count(DISTINCT accession) AS filings, min(fdate) AS first_filed, max(fdate) AS last_filed
    FROM wrdssec.wrds_forms_reg WHERE regrole IN ('REPORTING OWNER', 'FILED BY') AND {like} GROUP BY 1, 2", .con = con))
  if (!nrow(x)) return(tibble::tibble(owner = character(), owner_cik = character(), filings = integer(), first_filed = as.Date(character()), last_filed = as.Date(character())))
  # Whole words only: "BAKER" is not "BAKERSFIELD".
  has <- strsplit(gsub("[^A-Z0-9&]+", " ", gsub("[.']", "", x$owner)), " ", fixed = TRUE)
  whole <- vapply(has, function(h) all(words %in% h), NA)
  if (any(whole)) x <- x[whole, ]
  x$first_filed <- as.Date(x$first_filed); x$last_filed <- as.Date(x$last_filed); x$filings <- as.integer(x$filings)
  out <- dplyr::bind_rows(lapply(split(x, x$owner_cik), function(d) tibble::tibble(owner = d$owner[which.max(d$last_filed)], owner_cik = d$owner_cik[1L],
    filings = sum(d$filings), first_filed = min(d$first_filed), last_filed = max(d$last_filed))))
  out[order(-out$filings), ]
}

.owner_choose <- function(con, owner) {
  if (length(owner) != 1L || is.na(owner)) stop("Give one owner: a name in quotes, or an SEC number.", call. = FALSE)
  id <- if (is.numeric(owner)) format(owner, scientific = FALSE, trim = TRUE) else trimws(as.character(owner))
  if (grepl("^[0-9]{1,10}$", id)) return(sprintf("%010.0f", as.numeric(id)))
  found <- find_owner(id, con)
  if (!nrow(found)) stop("No owner found for \"", id, "\". Try the last name alone, or the fund's name.", call. = FALSE)
  if (nrow(found) == 1L) return(found$owner_cik)
  top <- utils::head(found, 15L)
  list_ <- paste0(seq_len(nrow(top)), ". ", top$owner, "  (SEC number ", sub("^0+", "", top$owner_cik), ", ", top$filings, " filings, ",
    format(top$first_filed, "%Y"), "-", format(top$last_filed, "%Y"), ")")
  if (!.wrds_can_ask()) {
    stop(nrow(found), " owners fit \"", id, "\". Use an SEC number, such as owner_holdings(", sub("^0+", "", top$owner_cik[1L]), "):\n", paste(list_, collapse = "\n"), call. = FALSE)
  }
  cat(paste0(list_, "\n"), sep = "")
  if (nrow(found) > nrow(top)) cat("... and ", nrow(found) - nrow(top), " more. Use find_owner() to see all.\n", sep = "")
  pick <- suppressWarnings(as.integer(.wrds_ask("Which number? (Enter to stop) ")))
  if (is.na(pick) || pick < 1L || pick > nrow(top)) stop("No owner chosen.", call. = FALSE)
  top$owner_cik[pick]
}

.owner_insider_forms <- c("3", "4", "5", "3/A", "4/A", "5/A")
.owner_13_forms <- c("SC 13D", "SC 13D/A", "SCHEDULE 13D", "SCHEDULE 13D/A", "SC 13G", "SC 13G/A", "SCHEDULE 13G", "SCHEDULE 13G/A")

owner_holdings <- function(owner, date = Sys.Date(), look_back = 15, include_13f = TRUE, con = wrds_start(reference = FALSE)) {
  ask <- .insider_inputs("1", date, look_back, NULL, "gvkey")
  from <- ask$start; date <- ask$date
  cik <- .owner_choose(con, owner)
  filings <- .owner_filings(con, cik, from, date)
  people <- .owner_people(con, cik, filings)
  name <- people$owner[match(cik, people$owner_cik)]
  funds <- if (include_13f) .owner_13f_filers(con, cik, people, filings, date) else NULL
  if (!nrow(filings) && !NROW(funds)) stop("SEC number ", sub("^0+", "", cik), " filed nothing here from ", from, " to ", date, ".", call. = FALSE)
  message(name, ": reports on ", length(unique(filings$issuer_cik)), " companies", if (NROW(funds)) paste0("; 13F reports from ", paste(funds$owner, collapse = ", ")), ".")
  company <- .owner_companies(con, filings, date)
  ins <- .owner_insider(con, cik, people, filings, company, date, look_back)
  sched <- .owner_schedule(con, cik, people, filings, company)
  f13 <- if (NROW(funds)) .owner_13f(con, funds, company, from, date)
  # CRSP runs a month or more behind. After its last day, its last day is used.
  last_day <- as.Date(.insider_query(con, glue::glue_sql("SELECT max(dlycaldt) AS last_day FROM {DBI::SQL(getOption('wrds.crsp_stock', 'crsp_q_stock'))}.dsf_v2 WHERE permno = 14593", .con = con))$last_day)
  priced <- min(date, last_day)
  if (priced < date) message("CRSP's data end on ", priced, ". Share counts, splits and trading status are from that day.")
  market <- .owner_market(con, c(company$permco, f13$permco), priced)
  out <- .owner_join(con, cik, name, date, priced, company, ins$company, sched, f13, market)
  attr(out, "owner") <- list(owner = name, owner_cik = cik)
  attr(out, "co_reporters") <- people
  attr(out, "filers_13f") <- funds
  attr(out, "insider_rows") <- ins$rows
  attr(out, "schedule_rows") <- sched
  attr(out, "filings") <- tibble::as_tibble(filings)
  attr(out, "not_matched") <- company[is.na(company$id), c("issuer_cik", "company")]
  attr(out, "source") <- "SEC filing records and 13F (wrdssec), filing text (wrds_sec_search), LSEG insider files (tr_insiders) and 13F (tr_13f), CRSP"
  out
}

# Forms 3, 4, 5, 13D and 13G this owner filed about other companies, alone or with others.
.owner_filings <- function(con, cik, from, date) {
  x <- .insider_query(con, glue::glue_sql("
    SELECT DISTINCT f.accession, f.form, f.fdate AS filed, f.fname, r.regcik AS issuer_cik, r.regconame AS company
    FROM wrdssec.wrds_forms f JOIN wrdssec.wrds_forms_reg r ON r.accession = f.accession AND r.regrole IN ('ISSUER', 'SUBJECT COMPANY')
    JOIN wrdssec.wrds_forms_reg me ON me.accession = f.accession AND me.regcik = f.cik AND me.regrole IN ('REPORTING OWNER', 'FILED BY')
    WHERE f.cik = {cik} AND f.form IN ({c(.owner_insider_forms, .owner_13_forms)*}) AND f.fdate BETWEEN {from} AND {date} AND r.regcik <> f.cik", .con = con))
  x$filed <- as.Date(x$filed); x$accession <- trimws(x$accession)
  x <- x[order(x$filed, x$accession), ]
  x$kind <- ifelse(x$form %in% .owner_insider_forms, "insider", "schedule")
  x[!duplicated(x[c("accession", "issuer_cik")]), ]
}

# The owner and those who signed the same forms. One step only: their own co-reporters are not followed.
.owner_people <- function(con, cik, filings) {
  a <- unique(filings$accession)
  x <- dplyr::bind_rows(lapply(split(a, ceiling(seq_along(a) / 500)), function(b) .insider_query(con, glue::glue_sql("
    SELECT DISTINCT accession, regcik AS owner_cik, regconame AS owner, fdate AS filed FROM wrdssec.wrds_forms_reg
    WHERE accession IN ({b*}) AND regrole IN ('REPORTING OWNER', 'FILED BY')", .con = con))))
  if (NROW(x)) {
    x$accession <- trimws(x$accession); x$filed <- as.Date(x$filed)
    x <- x[order(x$filed, decreasing = TRUE), ]
    n <- tapply(x$accession, x$owner_cik, function(v) length(unique(v)))
    recent <- x[x$filed >= max(x$filed) - 1826L, ]
    r <- tapply(recent$accession, recent$owner_cik, function(v) length(unique(v)))
    out <- x[!duplicated(x$owner_cik), c("owner_cik", "owner")]
    out$filings_together <- as.integer(n[out$owner_cik])
    out$share_recent <- round(as.numeric(r[out$owner_cik]) / length(unique(recent$accession)), 2)
    out$share_recent[is.na(out$share_recent)] <- 0
    out$last_together <- as.Date(as.numeric(tapply(as.numeric(x$filed), x$owner_cik, max))[match(out$owner_cik, sort(unique(x$owner_cik)))], origin = "1970-01-01")
    names_ <- tapply(x$owner, x$owner_cik, function(v) paste(unique(v), collapse = "; "))
    out$names_used <- as.character(names_[out$owner_cik])
  } else out <- data.frame(owner_cik = character(), owner = character(), filings_together = integer(), share_recent = numeric(), last_together = as.Date(character()), names_used = character())
  if (!cik %in% out$owner_cik) {
    me <- .insider_query(con, glue::glue_sql("SELECT coname AS owner FROM wrdssec.wrds_forms WHERE cik = {cik} ORDER BY fdate DESC LIMIT 1", .con = con))
    if (!nrow(me)) stop("SEC number ", sub("^0+", "", cik), " was not found.", call. = FALSE)
    out <- rbind(data.frame(owner_cik = cik, owner = me$owner[1L], filings_together = 0L, share_recent = 0, last_together = as.Date(NA), names_used = me$owner[1L]), out)
  }
  tibble::as_tibble(out[order(out$owner_cik != cik, -out$filings_together), ])
}

# Whose 13F covers this owner: its own, or else one by a co-reporter on at least a third of its recent forms.
.owner_13f_filers <- function(con, cik, people, filings, date) {
  ask <- unique(c(cik, people$owner_cik[people$share_recent >= 1 / 3]))
  new <- .insider_query(con, glue::glue_sql("SELECT cik AS owner_cik, max(rdate) AS last FROM wrdssec.wrds_13f_holdings WHERE cik IN ({ask*})
    AND rdate BETWEEN {date}::date - 400 AND {date} GROUP BY 1", .con = con))
  old <- .insider_query(con, glue::glue_sql("SELECT DISTINCT cik AS owner_cik, mgrno FROM wrdssec.wrds_13f_link WHERE cik IN ({ask*}) AND flag >= 2", .con = con))
  if (nrow(old) && date < as.Date("2013-12-31")) {
    old <- merge(old, .insider_query(con, glue::glue_sql("SELECT mgrno, max(rdate) AS last FROM tr_13f.s34type1 WHERE mgrno IN ({unique(old$mgrno)*})
      AND rdate BETWEEN {date}::date - 400 AND {date} GROUP BY 1", .con = con)), by = "mgrno")
  } else old$last <- rep(as.Date(NA), nrow(old))
  all_ <- rbind(data.frame(owner_cik = new$owner_cik, last = as.Date(new$last), mgrno = rep(NA_real_, nrow(new))),
    data.frame(owner_cik = old$owner_cik, last = as.Date(old$last), mgrno = as.numeric(old$mgrno)))
  have <- unique(all_$owner_cik[!is.na(all_$last)])
  if (!length(have)) return(NULL)
  if (cik %in% have) have <- cik
  out <- data.frame(owner_cik = have)
  out$owner <- people$owner[match(have, people$owner_cik)]
  out$last_report <- as.Date(vapply(have, function(k) max(as.numeric(all_$last[all_$owner_cik == k]), na.rm = TRUE), 1), origin = "1970-01-01")
  out$mgrno <- all_$mgrno[match(paste(have, TRUE), paste(all_$owner_cik, !is.na(all_$mgrno)))]
  out$share_recent <- people$share_recent[match(have, people$owner_cik)]
  tibble::as_tibble(out)
}

# One row per company: an ID the insider functions accept, and the CRSP company number.
.owner_companies <- function(con, filings, date) {
  f <- filings[order(filings$filed, decreasing = TRUE), ]
  x <- f[!duplicated(f$issuer_cik), c("issuer_cik", "company")]
  x$id <- rep(NA_character_, nrow(x)); x$id_type <- rep(NA_character_, nrow(x)); x$permco <- rep(NA_integer_, nrow(x)); x$gvkey <- rep(NA_character_, nrow(x))
  x$first <- as.Date(tapply(as.numeric(f$filed), f$issuer_cik, min)[x$issuer_cik], origin = "1970-01-01")
  x$last <- as.Date(tapply(as.numeric(f$filed), f$issuer_cik, max)[x$issuer_cik], origin = "1970-01-01")
  if (!nrow(x)) return(x)
  links <- DBI::SQL(getOption("wrds.crsp_ccm", "crsp_q_ccm")); stock <- DBI::SQL(getOption("wrds.crsp_stock", "crsp_q_stock"))
  for (b in split(seq_len(nrow(x)), ceiling(seq_len(nrow(x)) / 300))) {
    g <- .insider_query(con, glue::glue_sql("
      SELECT DISTINCT ON (c.cik) c.cik, c.gvkey, l.lpermco AS permco FROM comp.company c LEFT JOIN {links}.ccmxpf_lnkhist l ON l.gvkey = c.gvkey
        AND l.linktype IN ('LC', 'LU', 'LS') AND l.linkprim IN ('P', 'C') WHERE c.cik IN ({x$issuer_cik[b]*})
      ORDER BY c.cik, (l.lpermco IS NOT NULL) DESC, (l.linkdt <= {date}) DESC, l.linkdt DESC", .con = con))
    k <- match(x$issuer_cik[b], g$cik)
    x$gvkey[b] <- g$gvkey[k]; x$permco[b] <- as.integer(g$permco[k])
  }
  x$id <- x$gvkey; x$id_type <- ifelse(is.na(x$gvkey), NA, "gvkey")
  # Not in Compustat, or Compustat has no CRSP link: WRDS's CUSIP link, if the name agrees.
  left <- which(is.na(x$permco))
  for (b in split(left, ceiling(seq_along(left) / 300))) {
    l <- .insider_query(con, glue::glue_sql("
      SELECT DISTINCT w.cik, left(w.cusip, 6) AS cusip6, w.coname, w.cikdate2, n.permco, n.issuernm FROM wrdssec_common.wciklink_cusip w
      LEFT JOIN {stock}.stocknames_v2 n ON left(n.cusip, 6) = left(w.cusip, 6) WHERE w.cik IN ({x$issuer_cik[b]*}) AND w.validated <> 1", .con = con))
    if (!nrow(l)) next
    word <- function(v) sub(" .*", "", trimws(gsub("[^A-Z0-9]+", " ", sub("^THE ", "", toupper(v)))))
    fit <- !is.na(l$permco) & word(l$coname) == word(l$issuernm)
    l <- l[fit, ][order(l$cikdate2[fit], decreasing = TRUE), ]
    k <- match(x$issuer_cik[b], l$cik)
    hit <- !is.na(k)
    x$id[b[hit]] <- l$cusip6[k[hit]]; x$id_type[b[hit]] <- "cusip6"; x$permco[b[hit]] <- as.integer(l$permco[k[hit]])
  }
  # A company that changed SEC numbers, such as Google and Alphabet, is one company.
  x$key <- ifelse(is.na(x$permco), paste0("cik", x$issuer_cik), paste0("p", x$permco))
  x
}

.owner_quiet <- function(expr) suppressMessages(suppressWarnings(expr))

# The owner's lines from the insider forms, each block once.
.owner_insider <- function(con, cik, people, filings, company, date, look_back) {
  none <- list(rows = NULL, company = NULL)
  ins <- filings[filings$kind == "insider", ]
  c1 <- company[company$issuer_cik %in% ins$issuer_cik & !is.na(company$id), ]
  if (!nrow(c1)) return(none)
  # The newest SEC number's ID speaks for the company.
  c1 <- c1[!duplicated(c1$key), ]
  parts <- lapply(split(c1, c1$id_type), function(b) {
    h <- .owner_quiet(insider_holdings(b$id, date, look_back = look_back, id_type = b$id_type[1L], proxy_check = FALSE, con = con))
    z <- attr(h, "zero")
    pick <- function(d) {
      if (!NROW(d)) return(NULL)
      mine <- d$owner_cik %in% cik | d$accession %in% filings$accession
      # LSEG's number for this owner, once seen on one of its own forms.
      ids <- unique(d$insider_id[d$owner_cik %in% cik])
      d <- d[mine | (is.na(d$accession) & d$insider_id %in% ids), ]
      d$key <- b$key[d$input_index]
      d
    }
    list(rows = pick(as.data.frame(h)), zero = pick(z))
  })
  rows <- dplyr::bind_rows(lapply(parts, `[[`, "rows")); zero <- dplyr::bind_rows(lapply(parts, `[[`, "zero"))
  if (!nrow(rows) && !nrow(zero)) return(none)
  me <- .insider_words(strsplit(people$names_used[match(cik, people$owner_cik)], "; ", fixed = TRUE)[[1L]])
  others <- function(u) {
    if (!nrow(u)) return("")
    n <- unique(c(u$insider, unlist(strsplit(as.character(stats::na.omit(u$filed_with)), "; ", fixed = TRUE))))
    w <- .insider_words(n)
    paste(n[!vapply(w, function(a) any(vapply(me, setequal, NA, y = a)), NA)], collapse = "; ")
  }
  newest <- tapply(as.numeric(ins$filed), company$key[match(ins$issuer_cik, company$issuer_cik)], max)
  keys <- unique(c(if (nrow(rows)) rows$key, if (nrow(zero)) zero$key))
  out <- dplyr::bind_rows(lapply(keys, function(k) {
    r <- if (nrow(rows)) rows[rows$key == k, ] else data.frame()
    z <- if (nrow(zero)) zero[zero$key == k, ] else data.frame()
    use <- if (nrow(r)) r[r$counted %in% TRUE, ] else r
    note <- NULL
    if (!nrow(use) && NROW(r)) {
      # Only repeats of a block that a co-reporter reported elsewhere: the newest one.
      ok <- r[!grepl("more than all shares", r$why_not), ]
      if (nrow(ok)) { use <- ok[which.max(as.numeric(ok$held_on) * 1e12 + ok$shares), ]; note <- "block also reported by a co-reporter" }
    }
    big <- if (nrow(use)) use[which.max(use$economic_shares), ] else NULL
    num <- function(v) if (nrow(use)) sum(v, na.rm = !all(is.na(v))) else 0
    data.frame(key = k, insider_shares = num(use$economic_shares), insider_percent = if (nrow(use)) num(use$percent) else 0,
      insider_held_on = if (nrow(use)) big$held_on else max(z$held_on), insider_newest = as.Date(max(c(as.numeric(newest[k]), as.numeric(use$held_on)), na.rm = TRUE), origin = "1970-01-01"),
      insider_direct = if (nrow(use)) sum(use$economic_shares[use$held %in% "direct"]) else 0,
      insider_roles = paste(unique(stats::na.omit(c(use$role, z$role))), collapse = "; "),
      insider_sold = any(z$acquired_disposed %in% "disposed"), reported_as = paste(unique(use$insider), collapse = "; "),
      co_reporters = others(use),
      company_shares = if (nrow(use)) suppressWarnings(max(use$company_shares, na.rm = TRUE)) else NA_real_,
      insider_note = paste(c(note, unique(stats::na.omit(use$review))), collapse = "; "))
  }))
  out$company_shares[!is.finite(out$company_shares)] <- NA
  list(rows = tibble::as_tibble(rows), company = out)
}

# The newest 13D or 13G with numbers, for each company.
.owner_schedule <- function(con, cik, people, filings, company) {
  f <- filings[filings$kind == "schedule", ]
  if (!nrow(f)) return(NULL)
  f$key <- company$key[match(f$issuer_cik, company$issuer_cik)]
  f <- f[order(f$filed, f$accession, decreasing = TRUE), ]
  many <- length(unique(f$key))
  if (many > 300L) message("Reading 13D and 13G filings about ", many, " companies. This can take minutes; only the newest for each is read.")
  f <- f[stats::ave(seq_len(nrow(f)), f$key, FUN = seq_along) <= if (many > 300L) 1L else 4L, ]
  read <- .sched_fetch(con, unique(f[c("accession", "form")]))
  mine <- .insider_words(strsplit(people$names_used[match(cik, people$owner_cik)], "; ", fixed = TRUE)[[1L]])
  rows <- dplyr::bind_rows(lapply(seq_len(nrow(f)), function(i) {
    g <- read[[f$accession[i]]]
    r <- g$rows
    if (!NROW(r)) return(NULL)
    r <- r[!is.na(r$percent), ]
    if (!nrow(r)) return(NULL)
    w <- .insider_words(ifelse(is.na(r$person), "", r$person))
    fit <- vapply(w, function(a) max(vapply(mine, function(m) {
      n <- min(length(a), length(m)); if (n) length(intersect(a, m)) / n else 0 }, 1)), 1)
    best <- which(fit >= 0.99)
    top <- if (length(best)) best[which.max(r$percent[best])] else which.max(r$percent)
    event <- g$about$event
    if (is.null(event) || is.na(event) || event > f$filed[i] || f$filed[i] - event > 400L) event <- f$filed[i]
    data.frame(key = f$key[i], schedule_form = f$form[i], schedule_percent = r$percent[top], schedule_shares = r$shares[top], schedule_date = event, schedule_filed = f$filed[i],
      schedule_person = r$person[top], schedule_whose = if (length(best)) "the owner's own page" else "largest page in the group's filing",
      schedule_group_percent = max(r$percent), schedule_url = paste0("https://www.sec.gov/Archives/", f$fname[i]), accession = f$accession[i])
  }))
  if (!NROW(rows)) return(NULL)
  rows <- rows[!duplicated(rows$key), ]
  unread <- vapply(rows$key, function(k) sum(f$key == k & f$filed > rows$schedule_filed[match(k, rows$key)]), 1L)
  rows$schedule_note <- ifelse(unread > 0L, paste(unread, "newer filing(s) without numbers"), "")
  rows
}

# 13F: the newest quarter in full, and whether each company was ever listed before. SEC data from mid-2013, LSEG earlier.
.owner_13f <- function(con, funds, company, from, date) {
  start <- as.Date("2013-06-30")
  stock <- DBI::SQL(getOption("wrds.crsp_stock", "crsp_q_stock"))
  codes <- data.frame(cusip6 = character(), permco = integer(), name = character())
  if (any(!is.na(company$permco))) codes <- .insider_query(con, glue::glue_sql("SELECT DISTINCT left(cusip, 6) AS cusip6, permco FROM {stock}.stocknames_v2
    WHERE permco IN ({unique(stats::na.omit(company$permco))*}) AND length(cusip) = 8", .con = con))
  sec <- function(extra) .insider_query(con, glue::glue_sql("
    SELECT h.cik AS owner_cik, h.rdate, h.form, h.fname, h.fdate AS filed, upper(left(h.cusip, 6)) AS cusip6, max(h.nameofissuer) AS name, sum(h.sshprnamt)::double precision AS shares,
      min(s.kind) AS kind FROM wrdssec.wrds_13f_holdings h LEFT JOIN (SELECT DISTINCT fname, amendmenttype AS kind FROM wrdssec.wrds_13f_summary WHERE cik IN ({funds$owner_cik*})) s ON s.fname = h.fname
    WHERE h.cik IN ({funds$owner_cik*}) AND h.sshprnamttype = 'SH' AND h.putcall IS NULL AND {extra} GROUP BY 1, 2, 3, 4, 5, 6", .con = con))
  lseg <- function(extra) if (any(!is.na(funds$mgrno))) .insider_query(con, glue::glue_sql("
    SELECT DISTINCT ON (mgrno, rdate, cusip) mgrno, rdate, left(cusip, 6) AS cusip6, stkname AS name, shares::double precision AS shares, fdate AS filed FROM tr_13f.s34
    WHERE mgrno IN ({stats::na.omit(funds$mgrno)*}) AND shares > 0 AND {extra} ORDER BY mgrno, rdate, cusip, fdate", .con = con))
  tidy_lseg <- function(x) if (NROW(x)) data.frame(owner_cik = funds$owner_cik[match(x$mgrno, funds$mgrno)], rdate = as.Date(x$rdate), form = "13F (LSEG)", fname = paste("lseg", x$mgrno, x$rdate),
    filed = as.Date(x$filed), cusip6 = x$cusip6, name = x$name, shares = x$shares, kind = NA_character_)
  tidy_sec <- function(x) { if (NROW(x)) { x$rdate <- as.Date(x$rdate); x$filed <- as.Date(x$filed) }; x }
  last <- funds$last_report
  now <- dplyr::bind_rows(lapply(seq_len(nrow(funds)), function(i) {
    if (funds$last_report[i] >= start) tidy_sec(sec(glue::glue_sql("h.cik = {funds$owner_cik[i]} AND h.rdate = {last[i]}", .con = con)))
    else if (!is.na(funds$mgrno[i])) tidy_lseg(lseg(glue::glue_sql("mgrno = {funds$mgrno[i]} AND rdate = {last[i]}", .con = con)))
  }))
  past <- NULL
  if (nrow(codes)) {
    past <- dplyr::bind_rows(lapply(split(unique(codes$cusip6), ceiling(seq_along(unique(codes$cusip6)) / 300)), function(b) rbind(
      if (date >= start) tidy_sec(sec(glue::glue_sql("upper(left(h.cusip, 6)) IN ({b*}) AND h.rdate BETWEEN {from} AND {date}", .con = con))),
      if (from < start) tidy_lseg(lseg(glue::glue_sql("left(cusip, 6) IN ({b*}) AND rdate BETWEEN {from} AND {min(date, start - 1)}", .con = con))))))
  }
  if (!NROW(now) && !NROW(past)) return(NULL)
  # An amendment either replaces the report or adds to it.
  final <- function(x) {
    if (!NROW(x)) return(x)
    dplyr::bind_rows(lapply(split(x, paste(x$owner_cik, x$rdate)), function(d) {
      f <- unique(d[c("fname", "form", "filed", "kind")])
      n <- table(d$fname)
      adds <- f$kind %in% "NEW HOLDINGS" | (grepl("/A", f$form) & !f$kind %in% "RESTATEMENT" & as.numeric(n[f$fname]) < 0.5 * max(n))
      base <- f[!adds, ]
      base <- if (nrow(base)) base$fname[order(base$filed, grepl("/A", base$form), decreasing = TRUE)][1L]
      d <- d[d$fname %in% c(base, f$fname[adds]), ]
      stats::aggregate(shares ~ owner_cik + rdate + cusip6 + name, d, sum)
    }))
  }
  now <- final(now); past <- final(past)
  # CUSIPs of 13F stocks that this owner never filed another form about.
  more <- setdiff(unique(now$cusip6), codes$cusip6)
  for (b in split(more, ceiling(seq_along(more) / 500))) codes <- rbind(codes[c("cusip6", "permco")], .insider_query(con, glue::glue_sql("
    SELECT DISTINCT ON (left(cusip, 6)) left(cusip, 6) AS cusip6, permco FROM {stock}.stocknames_v2 WHERE left(cusip, 6) IN ({b*})
    AND length(cusip) = 8 ORDER BY left(cusip, 6), abs(least(nameenddt, {date}) - {date}::date)", .con = con)))
  key <- function(x) {
    p <- codes$permco[match(x$cusip6, codes$cusip6)]
    x$permco <- as.integer(p); x$key <- ifelse(is.na(p), paste0("cusip", x$cusip6), paste0("p", p)); x
  }
  now <- if (NROW(now)) key(now); past <- if (NROW(past)) key(past)
  keys <- unique(c(now$key, past$key))
  out <- dplyr::bind_rows(lapply(keys, function(k) {
    a <- if (NROW(now)) now[now$key == k, ] else now
    b <- if (NROW(past)) past[past$key == k, ] else past
    when <- if (NROW(a)) max(a$rdate) else max(funds$last_report)
    b <- if (NROW(b)) b[b$rdate < when, ]
    before <- if (NROW(b)) b[b$rdate == max(b$rdate), ]
    data.frame(key = k, permco = c(a$permco, b$permco)[1L], f13_name = c(a$name, b$name)[1L], f13_shares = if (NROW(a)) sum(a$shares) else 0, f13_date = when,
      f13_last_listed = if (NROW(a)) max(a$rdate) else max(b$rdate), f13_last_shares = if (NROW(before)) sum(before$shares) else NA_real_,
      f13_filer = paste(unique(funds$owner[match(if (NROW(a)) a$owner_cik else b$owner_cik, funds$owner_cik)]), collapse = "; "))
  }))
  out
}

# Is the company trading on the date, and with how many shares?
.owner_market <- function(con, permcos, date) {
  permcos <- unique(stats::na.omit(permcos))
  if (!length(permcos)) return(NULL)
  stock <- DBI::SQL(getOption("wrds.crsp_stock", "crsp_q_stock"))
  dplyr::bind_rows(lapply(split(permcos, ceiling(seq_along(permcos) / 500)), function(b) .insider_query(con, glue::glue_sql("
    SELECT n.permco, (array_agg(n.issuernm ORDER BY n.nameenddt DESC))[1] AS crsp_name, max(n.nameenddt) AS last_day, min(n.namedt) AS first_day,
      (SELECT sum(z.so) FROM (SELECT DISTINCT ON (m.permno) m.shrout::double precision * 1000 AS so FROM {stock}.dsf_v2 m WHERE m.permco = n.permco
        AND m.dlycaldt BETWEEN {date}::date - 10 AND {date} AND m.shrout > 0 AND m.tradingstatusflg <> 'X' ORDER BY m.permno, m.dlycaldt DESC) z) AS outstanding
    FROM {stock}.stocknames_v2 n WHERE n.permco IN ({b*}) GROUP BY n.permco", .con = con))))
}

# Shares on one day in another day's split terms.
.owner_split <- function(con, permco, from, to) {
  out <- rep(1, length(permco))
  ok <- which(!is.na(permco) & !is.na(from) & from < to)
  if (!length(ok)) return(out)
  stock <- DBI::SQL(getOption("wrds.crsp_stock", "crsp_q_stock"))
  for (b in split(ok, ceiling(seq_along(ok) / 200))) {
    values <- DBI::SQL(paste(glue::glue_sql("({b}::integer, {as.integer(permco[b])}::integer, {from[b]}::date, {to}::date)", .con = con), collapse = ", "))
    f <- .insider_query(con, glue::glue_sql("
      WITH i(k, permco, a, b) AS (VALUES {values})
      SELECT DISTINCT ON (i.k) i.k, x.f AS before, y.f AS after FROM i
      JOIN LATERAL (SELECT m.permno, m.dlycumfacshr::double precision AS f FROM {stock}.dsf_v2 m WHERE m.permco = i.permco AND m.dlycaldt BETWEEN i.a - 10 AND i.a
        AND m.dlycumfacshr > 0 ORDER BY m.dlycaldt DESC LIMIT 1) x ON true
      JOIN LATERAL (SELECT m.dlycumfacshr::double precision AS f FROM {stock}.dsf_v2 m WHERE m.permno = x.permno AND m.dlycaldt BETWEEN i.b - 10 AND i.b
        AND m.dlycumfacshr > 0 ORDER BY m.dlycaldt DESC LIMIT 1) y ON true", .con = con))
    if (nrow(f)) out[f$k] <- f$before / f$after
  }
  out
}

.owner_join <- function(con, cik, name, date, priced, company, ins, sched, f13, market) {
  keys <- as.character(unique(c(ins$key, sched$key, f13$key, company$key)))
  x <- data.frame(key = keys)
  add <- function(x, d) { if (!NROW(d)) return(x); merge(x, d, by = "key", all.x = TRUE, sort = FALSE) }
  one <- company[order(company$last, decreasing = TRUE), ]
  one <- one[!duplicated(one$key), c("key", "company", "issuer_cik", "gvkey", "permco")]
  x <- add(x, one)
  need <- function(cols, value) for (v in cols) if (is.null(x[[v]])) x[[v]] <<- rep(value, nrow(x))
  x <- add(x, ins); x <- add(x, sched[setdiff(names(sched), "accession")])
  if (NROW(f13)) { f <- f13; names(f)[names(f) == "permco"] <- "f13_permco"; x <- add(x, f) }
  need(c("company", "issuer_cik", "gvkey", "insider_roles", "reported_as", "co_reporters", "insider_note", "schedule_form", "schedule_person", "schedule_whose", "schedule_url",
         "schedule_note", "f13_name", "f13_filer"), NA_character_)
  need(c("permco", "f13_permco"), NA_integer_); need("insider_sold", NA)
  need(c("insider_shares", "insider_percent", "insider_direct", "company_shares", "schedule_percent", "schedule_shares", "schedule_group_percent", "f13_shares", "f13_last_shares"), NA_real_)
  need(c("insider_held_on", "insider_newest", "schedule_date", "schedule_filed", "f13_date", "f13_last_listed"), as.Date(NA))
  x$permco <- ifelse(is.na(x$permco), x$f13_permco, x$permco)
  m <- match(x$permco, market$permco)
  x$company <- ifelse(is.na(x$company), ifelse(is.na(m), x$f13_name, market$crsp_name[m]), x$company)
  x$outstanding <- if (NROW(market)) market$outstanding[m] else rep(NA_real_, nrow(x))
  x$trading <- if (NROW(market)) ifelse(is.na(m), NA, !is.na(x$outstanding)) else rep(NA, nrow(x))
  x$company_shares <- ifelse(is.na(x$company_shares), x$outstanding, x$company_shares)
  x$schedule_shares <- x$schedule_shares * .owner_split(con, x$permco, x$schedule_date, priced)
  x$f13_shares <- x$f13_shares * .owner_split(con, x$permco, x$f13_date, priced)
  x <- .owner_status(x, date)
  blind <- sum(grepl("no number could be read", x$why) & x$status != "company gone")
  if (blind) message(blind, " of ", nrow(x), " companies had forms but no number that could be read. They are marked unclear.")
  x$percent <- ifelse(x$source %in% "insider forms" & !is.na(x$insider_percent), x$insider_percent, 100 * x$shares / x$company_shares)
  # A Schedule 13D percent is of one class and may add unissued shares; use it when there is no count.
  x$percent <- ifelse(is.na(x$percent) & x$source %in% "13D/13G", x$schedule_percent, x$percent)
  x$percent[x$status == "company gone"] <- NA
  odd <- which(x$percent > 100)
  x$note[odd] <- trimws(paste(x$note[odd], "more than all shares; check", sep = "; "), whitespace = "[; ]")
  x$percent[odd] <- NA
  out <- tibble::tibble(owner = rep(name, nrow(x)), owner_cik = rep(cik, nrow(x)), as_of = rep(date, nrow(x)), x[c("company", "status", "shares", "percent", "source", "source_date", "why", "note",
    "insider_shares", "insider_percent", "insider_newest", "insider_held_on", "insider_direct", "insider_roles", "reported_as", "co_reporters",
    "schedule_form", "schedule_percent", "schedule_shares", "schedule_date", "schedule_filed", "schedule_whose", "schedule_person", "schedule_group_percent", "schedule_url",
    "f13_shares", "f13_date", "f13_last_listed", "f13_filer", "trading", "company_shares", "gvkey", "permco", "issuer_cik")])
  rank <- match(out$status, c("current", "unclear", "probably sold", "none reported", "company gone"))
  out[order(rank, -ifelse(is.na(out$percent), -1, out$percent)), ]
}

# The newest report decides. A 13F that dropped the stock means probably sold. An old report means unclear.
.owner_status <- function(x, date) {
  n <- nrow(x)
  x$status <- x$source <- x$why <- rep(NA_character_, n); x$shares <- rep(NA_real_, n); x$source_date <- rep(as.Date(NA), n); x$note <- rep("", n)
  zero_ <- function(v) v %in% 0
  say <- function(v) format(round(v), big.mark = ",", trim = TRUE, scientific = FALSE)
  for (i in seq_len(n)) {
    d <- c("insider forms" = as.numeric(x$insider_newest[i]), "13D/13G" = as.numeric(x$schedule_date[i]), "13F" = as.numeric(x$f13_date[i]))
    s <- c("insider forms" = x$insider_shares[i], "13D/13G" = x$schedule_shares[i], "13F" = x$f13_shares[i])
    # A percent without a share count still counts as a report.
    if (is.na(s[2L]) && !is.na(x$schedule_percent[i])) s[2L] <- if (!is.na(x$outstanding[i])) x$schedule_percent[i] / 100 * x$outstanding[i] else if (x$schedule_percent[i] == 0) 0 else NA
    have <- which(!is.na(d) & (!is.na(s) | names(d) == "13D/13G"))
    if (!length(have)) {
      gone <- x$trading[i] %in% FALSE
      x$status[i] <- if (gone) "company gone" else "unclear"
      x$why[i] <- paste0("filed forms", if (gone) ", not trading on this date" else "", "; no number could be read")
      next
    }
    use <- have[order(-d[have], have)][1L]
    x$source[i] <- names(d)[use]; x$source_date[i] <- as.Date(d[use], origin = "1970-01-01"); x$shares[i] <- s[use]
    age <- as.numeric(date - x$source_date[i]) / 365.25
    # Officers and directors must report every trade. Other owners can stop filing once they fall to 10% (or 5%).
    must <- use == 1L && grepl("director|officer|chief|chair|president|counsel", x$insider_roles[i])
    # A first form can list no shares at all.
    never <- zero_(s[use]) && use == 1L && !isTRUE(x$insider_sold[i]) && !isTRUE(x$schedule_shares[i] > 0) && is.na(x$f13_date[i])
    zero <- zero_(s[use])
    x$status[i] <- if (x$trading[i] %in% FALSE) "company gone" else if (never) "none reported" else if (zero) "probably sold" else if (age <= if (must) 2 else 1) "current" else "unclear"
    x$why[i] <- if (x$trading[i] %in% FALSE) "not trading on this date" else if (zero && use == 3L) paste0("in the 13F on ", x$f13_last_listed[i], ", not in it on ", x$f13_date[i]) else
      if (zero) paste0("newest ", names(d)[use], " report shows none") else paste0("newest report: ", names(d)[use], ", ", x$source_date[i])
    notes <- c(x$insider_note[i], x$schedule_note[i])
    # Two reports within a year of each other that are far apart.
    near <- have[d[have] >= d[use] - 366 & have != use & !is.na(s[have])]
    # 13D counts one class and the insider total counts all, so compare their percents instead.
    alike <- isTRUE(min(x$insider_percent[i], x$schedule_percent[i]) >= 0.8 * max(x$insider_percent[i], x$schedule_percent[i]))
    if (all(c(1L, 2L) %in% c(use, near)) && (alike || x$insider_shares[i] %in% 0 || isTRUE(x$schedule_percent[i] > x$insider_percent[i]))) near <- setdiff(near, 1:2)
    for (j in near) if (!zero && max(s[c(use, j)]) > 0 && min(s[c(use, j)]) < 0.8 * max(s[c(use, j)])) notes <- c(notes, paste0(names(d)[j], " showed ", say(s[j]), " on ", as.Date(d[j], origin = "1970-01-01")))
    x$note[i] <- paste(notes[!is.na(notes) & nzchar(notes)], collapse = "; ")
  }
  x
}
