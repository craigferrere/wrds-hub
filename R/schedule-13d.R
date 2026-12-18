# Schedule 13D and 13G: owners of more than 5% of a class.
# Reads the cover pages in WRDS's copy of the SEC filings. One row per reporting person.

# A number as printed: "1,234,567", "-0-", "None". A footnote mark can stick to the end ("1,234,5671").
.sched_number <- function(text) {
  if (is.na(text)) return(NA_real_)
  t <- gsub("(?<=[0-9]),\\s+(?=[0-9]{3}([^0-9]|$))", ",", toupper(text), perl = TRUE)
  t <- gsub("\\((SEE|INCLUD|ITEM|ROW|[0-9A-Z*]{1,2}\\))[^)]*\\)?", " ", t, perl = TRUE)
  t <- gsub("\\b(ITEMS?|ROWS?|NOTES?|FOOTNOTES?|PARTS?|SECTIONS?|RULES?|PAGES?|EXHIBITS?)\\s*[0-9]+[A-Z]?(\\([A-Z0-9]+\\))*", " ", t, perl = TRUE)
  grouped <- regmatches(t, gregexpr("(?<![0-9,.])[0-9]{1,3}([,.][0-9]{3})+(?![0-9]{3})", t, perl = TRUE))[[1L]]
  if (length(grouped)) return(max(as.numeric(gsub("[,.]", "", grouped))))
  plain <- regmatches(t, gregexpr("(?<![0-9.,$#-])[0-9]{4,12}(\\.[0-9]{1,4})?(?![0-9-])", t, perl = TRUE))[[1L]]
  if (length(plain)) return(max(as.numeric(plain)))
  if (grepl("(-\\s*0\\s*-|\\bNONE\\b|\\bNIL\\b|\\bZERO\\b|\\bN/A\\b|\\bNOT APPLICABLE\\b|(^|[^0-9.,])0([^0-9.,%]|$))", t, perl = TRUE)) return(0)
  small <- regmatches(t, gregexpr("(?<![0-9.,$#(])[1-9][0-9]{1,2}(?![0-9,.%)])", t, perl = TRUE))[[1L]]
  if (length(small)) as.numeric(small[1L]) else NA_real_
}

.sched_percent <- function(text) {
  if (is.na(text)) return(NA_real_)
  t <- gsub("\\bROWS?\\s*\\(?\\s*[0-9]+\\s*\\)?|\\bITEMS?\\s*[0-9]+[A-Z]?|\\bNOTE\\s*[0-9]+|\\(\\s*[0-9]{1,2}\\s*\\)", " ", toupper(text), perl = TRUE)
  t <- gsub("(?<=[0-9]),(?=[0-9]{1,2}\\s*%)", ".", t, perl = TRUE)
  pull <- function(p) { v <- suppressWarnings(as.numeric(regmatches(t, gregexpr(p, t, perl = TRUE))[[1L]])); v[!is.na(v) & v <= 100] }
  v <- pull("(?<![0-9.,])([0-9]{1,3}(\\.[0-9]+)?|\\.[0-9]+)(?=\\s*(%|PERCENT))")
  if (!length(v)) v <- pull("(?<![0-9.,])([0-9]{0,3}\\.[0-9]+)(?![0-9,])")
  if (length(v)) return(v[1L])
  if (grepl("(-\\s*0\\s*-|\\bNONE\\b|\\bNIL\\b|\\bZERO\\b|\\bN/A\\b|(^|[^0-9.,])0([^0-9.,]|$))", t, perl = TRUE)) return(0)
  v <- pull("(?<![0-9.,])[1-9][0-9]{0,2}(?![0-9.,])")
  if (length(v)) v[1L] else NA_real_
}

# Who the filing is about and who filed it, from the SEC header.
.sched_header <- function(text) {
  head <- sub("(?s)</(SEC|IMS)-HEADER>.*", "", substr(text, 1L, 60000L), perl = TRUE)
  part <- function(label) {
    k <- regmatches(head, gregexpr(paste0("(?s)", label, ":?\\s*\\n.*?(?=\\n(SUBJECT COMPANY|FILED BY)|$)"), head, perl = TRUE))[[1L]]
    list(cik = trimws(sub(".*?CENTRAL INDEX KEY:\\s*([0-9]+).*", "\\1", gsub("\n", " ", k))),
         name = trimws(sub("\\s*CENTRAL INDEX KEY.*", "", sub(".*?COMPANY CONFORMED NAME:\\s*", "", gsub("\n", " ", k)))))
  }
  list(subject = part("SUBJECT COMPANY"), filer = part("FILED BY"))
}

.sched_clean_name <- function(x) {
  x <- gsub("\\s+", " ", x)
  x <- gsub("(?i)(S\\.?\\s?S\\.?\\s*(OR|AND|/)\\s*)?I\\.?\\s?R\\.?\\s?S\\.?\\s*(EMPLOYER\\s*)?IDENTIFICATION\\s*(NOS?|NUMBERS?)?\\.?\\s*(\\(S\\))?\\s*(OF)?\\s*(THE)?\\s*(ABOVE|REPORTING)?\\s*PERSONS?\\s*(\\(S\\))?\\s*", " ", x, perl = TRUE)
  x <- gsub("(?i)\\(?ENTITIES ONLY\\)?|\\bNOT APPLICABLE\\b|\\bN/A\\b|\\(?SEE INSTRUCTIONS\\)?|I\\.?R\\.?S\\.? IDENTIFICATION NOS?\\.?( OF ABOVE PERSONS?)?|\\(?(OR )?(S\\.?S\\.?|I\\.?R\\.?S\\.?|EIN|TAX)\\s*(I\\.?D\\.?)?\\s*(OR\\s*I\\.?R\\.?S\\.?)?\\s*(IDENTIFICATION)?\\s*(NO|NUMBER|#)S?\\.?:?(\\s*OF ABOVE PERSONS?)?", " ", x, perl = TRUE)
  x <- gsub("[0-9]{2}-[0-9]{7}|[0-9X#*]{3}-[0-9X#*]{2}-[0-9X#*]{4}|#{3}-?#{2}-?#{4}", " ", x)
  x <- gsub("[-_=|]{2,}|\\(\\s*S?\\s*\\)|\\[\\s*\\]", " ", x)
  x <- gsub("^[\\s:;.,*()|/-]+|[\\s:;,*(|/-]+$", "", gsub("\\s+", " ", x), perl = TRUE)
  x <- sub("(?i)^(S\\)?[.:]?\\s+)?(OF ABOVE PERSONS?|ABOVE PERSONS?)[:.]?\\s*", "", x, perl = TRUE)
  x <- sub("(?i)^.*CUSIP N[O0]\\.?:?\\s*[0-9A-Z][0-9A-Z -]{5,12}", "", x, perl = TRUE)
  x <- sub("(?i)\\s*((I\\.?D|FEI|EIN|TAX)\\.? ?(I\\.?D\\.? ?)?(N[O0]\\.?|#)?|[#-]?\\s*[0-9(]{0,2}[0-9][.)]?\\s*(CHECK.*)?|[-:(])\\s*$", "", sub("(?i)\\s*2[.)]?\\s*CHECK (THE )?(BOX|APP).*$", "", x, perl = TRUE), perl = TRUE)
  x <- gsub("(?i)^S\\.?S\\.?\\s*(OR\\s*(I\\.?R\\.?S\\.?)?)?\\s*IDENTIFICATION NOS?\\.?\\s*(OF ABOVE PERSONS?)?[\\s.:]*|\\s+(S\\.?S\\.?|I\\.?R\\.?S\\.?)\\s*(OR\\s*I\\.?R\\.?S\\.?)?\\s*(IDENTIFICATION\\s*)?(NOS?|#|N)\\.?(\\s*OF ABOVE PERSONS?)?.{0,15}$|\\s+I\\.D\\. NO\\.?$", "", x, perl = TRUE)
  x <- gsub("^[\\s:;.,*()|/-]+|[\\s:;,*(|/-]+$", "", x, perl = TRUE)
  x <- sub("^1\\s*[.)]?\\s+(?=[A-Z])", "", x, perl = TRUE)
  x <- gsub("(?i)^(OPTIONAL|REPORTING INDIVIDUAL)\\)\\s*|[-#]*\\s*(IDENTIFICATION )?Nos\\.? of Above Persons?", "", x, perl = TRUE)
  x[grepl("(?i)(VOTING|DISPOSITIVE) POWER|AGGREGATE AMOUNT", x, perl = TRUE)] <- NA_character_
  ifelse(nchar(x) < 2L | nchar(x) > 400L, NA_character_, substr(trimws(x), 1L, 150L))
}

# Since December 2024 the SEC takes these as data. WRDS keeps the values, one per line.
.sched_new_style <- function(body) {
  v <- trimws(strsplit(body, "\n", fixed = TRUE)[[1L]])
  v <- v[nzchar(v)]
  number <- grepl("^[0-9]+(\\.[0-9]+)?$", v)
  n <- length(v)
  # The percent is the last number before the person's type. Yes/no and zero lines may be left out.
  code <- grepl("^(IN|CO|PN|IA|HC|OO|EP|BK|BD|IV|IC|SA|CP|FI)$", v)
  at <- which(number & c(code[-1L], FALSE))
  rows <- lapply(at, function(p) {
    i <- p - 1L
    if (i >= 1L && v[i] %in% c("Y", "N", "true", "false")) i <- i - 1L
    last <- i
    while (i >= 1L && number[i] && last - i < 5L) i <- i - 1L
    k <- as.numeric(v[seq_len(last - i) + i])
    if (!length(k) || as.numeric(v[p]) > 100.5) return(NULL)
    # Going back: citizenship, legal proceedings (Y or N), sources of funds, group box, name.
    j <- i
    while (j > 1L && (grepl("^[A-Z0-9]{1,2}$", v[j]) || tolower(v[j]) %in% c("a", "b", "true", "false"))) j <- j - 1L
    five <- length(k) == 5L
    data.frame(person = v[j], sole_vote = if (five) k[1L] else NA_real_, shared_vote = if (five) k[2L] else NA_real_,
      sole_sell = if (five) k[3L] else NA_real_, shared_sell = if (five) k[4L] else NA_real_, shares = k[length(k)],
      percent = as.numeric(v[p]), person_type = v[p + 1L])
  })
  do.call(rbind, rows)
}

.sched_old_style <- function(body) {
  t <- gsub("[-_=]{3,}|\\.{2,}", " ", body)
  t <- gsub("\\s+", " ", gsub("<PAGE>|</?[A-Z]{1,2}>", " ", t))
  labels <- c(sole_vote = "SOLE (VOTING POWER|POWER TO VOTE)", shared_vote = "SHARED (VOTING POWER|POWER TO VOTE)",
    sole_sell = "SOLE (DISPOSITI(VE|ON)|INVESTMENT) POWER", shared_sell = "SHARED (DISPOSITI(VE|ON)|INVESTMENT) POWER",
    shares = "AGGREGATE (AMOUNT|NUMBER)( OF)?( SHARES)?( BENEFICIALLY| BENEFICIAL)?( OWNED| OWNERSHIP)?( BY)?( EACH| THE| SUCH)?( REPORTING)?( PERSONS?)?( ?\\(S\\))?( WITH)?",
    box = "(CHECK (BOX )?)?IF (THE )?AGGREGATE", percent = "PERCENT(AGE)? OF (THE )?CLASS( OF SECURITIES)? (RE)?PRESENTED( BY)?( THE)?( AMOUNT)?( IN)?( ROW)?( ?\\(? ?[0-9]{1,2}(?![0-9]|[.][0-9]|\\s*%) ?\\)?)?",
    type = "TYPE OF (REPORTING )?PERSON")
  # Some filings lose the spaces between words.
  hit <- function(p) {
    m <- gregexpr(paste0("(?i)", gsub(" ", "\\s*", gsub(" ?", " ", p, fixed = TRUE), fixed = TRUE)), t, perl = TRUE)[[1L]]
    if (m[1L] < 0L) NULL else data.frame(from = as.integer(m), to = as.integer(m) + attr(m, "match.length"))
  }
  found <- lapply(labels, hit)
  # Row 12 also says "aggregate amount".
  if (!is.null(found$shares) && !is.null(found$box)) {
    inside <- vapply(found$shares$from, function(a) any(a >= found$box$from & a <= found$box$to), NA)
    found$shares <- if (all(inside)) NULL else found$shares[!inside, ]
  }
  # Each cover page starts at its name line and holds one set of rows.
  anchor <- found$percent
  if (is.null(anchor)) anchor <- found$shares
  if (is.null(anchor)) return(NULL)
  who <- hit("NAMES? ?(\\(S\\))? ?OF (THE )?(ABOVE |EACH )?(REPORTING )?PERSONS? ?(\\(S\\))?|REPORTING PERSONS? ?(\\(S\\))? ?[:.-]")
  box2 <- hit("CHECK (THE )?(APPROPRIATE )?(BOX|ROW|LINE)|MEMBER OF A GROUP")
  every <- do.call(rbind, found)
  starts <- sort(c(every$from, nchar(t) + 1L))
  before <- 0L
  rows <- lapply(seq_len(nrow(anchor)), function(i) {
    end <- if (i < nrow(anchor)) anchor$from[i + 1L] else nchar(t)
    lo <- before
    before <<- anchor$to[i]
    value <- function(key) {
      k <- found[[key]]
      if (is.null(k)) return(NA_character_)
      k <- if (key %in% c("percent")) k[k$from == anchor$from[i], ] else k[k$from >= lo & k$from <= anchor$from[i], ]
      if (!nrow(k)) return(NA_character_)
      k <- k[nrow(k), ]
      stop_ <- min(starts[starts >= k$to], k$to + if (key == "percent") 160L else 260L)
      substr(t, k$to, stop_ - 1L)
    }
    # Drop the next row's number, left at the end of the text ("1,000 8." before "SHARED VOTING POWER").
    trim <- function(x) sub("(^|\\s)[(\\[]?[0-9]{1,2}[\\s.):\\]]*$", "", sub("(?i)(NUMBER OF|SHARES|BENEFICIALLY|OWNED BY|EACH|REPORTING|PERSON|WITH|\\s)+$", "", x, perl = TRUE), perl = TRUE)
    num <- function(key) {
      raw <- value(key); if (is.na(raw)) return(NA_real_)
      cut <- trim(raw)
      v <- .sched_number(cut)
      # Nothing left: either a lone zero, or an empty row followed by the next row's number.
      if (is.na(v) && !grepl("[0-9]", cut)) v <- if (grepl("(^|[^0-9.,])0([^0-9.,]|$)", raw)) 0 else NA_real_
      v
    }
    w <- if (is.null(who)) NULL else who[who$from >= lo & who$from < anchor$from[i], ]
    name <- NA_character_
    if (NROW(w)) {
      # The last name line before this page's voting rows.
      k <- found$sole_vote
      k <- if (is.null(k)) integer() else k$from[k$from >= lo & k$from < anchor$from[i]]
      near <- if (length(k)) w[w$from < k[1L], ] else w
      w <- if (nrow(near)) near[nrow(near), ] else w[1L, ]
      b <- if (is.null(box2)) integer() else box2$from[box2$from > w$to]
      name <- .sched_clean_name(substr(t, w$to, min(c(b, w$to + 300L)) - 1L))
    }
    raw <- value("percent")
    cut <- regexpr("(?i)\\b1[0-9]\\.?\\s*TYPE OF|TYPE OF REPORTING", raw, perl = TRUE)
    if (!is.na(cut) && cut > 0L) raw <- substr(raw, 1L, cut - 1L)
    k <- if (is.null(found$type)) NULL else found$type[found$type$from >= anchor$to[i] & found$type$from < end, ]
    type <- if (NROW(k)) regmatches(x <- substr(t, k$to[1L], k$to[1L] + 80L), regexpr("\\b(IN|CO|PN|IA|HC|OO|EP|BK|BD|IV|IC|SA|CP|FI)\\b", x)) else character()
    data.frame(person = name, sole_vote = num("sole_vote"), shared_vote = num("shared_vote"), sole_sell = num("sole_sell"),
      shared_sell = num("shared_sell"), shares = num("shares"), percent = .sched_percent(sub("\\s*1[24][\\s.):]*$", "", raw, perl = TRUE)),
      person_type = if (length(type)) type else NA_character_)
  })
  out <- do.call(rbind, rows)
  # A mention in the body text has no rows of its own.
  out[!(is.na(out$shares) & is.na(out$percent)) & !(is.na(out$shares) & is.na(out$sole_vote)), ]
}

# Short forms with numbered items and no labels: "Item 9: 311,800 ... Item 13: 4.28%" (13D) or "... Item 11: 4.28%" (13G).
.sched_item_style <- function(body) {
  t <- gsub("\\s+", " ", body)
  at <- gregexpr("(?i)Item 1:\\s", t, perl = TRUE)[[1L]]
  if (at[1L] < 0L) return(NULL)
  page <- substring(t, at, c(at[-1L] - 1L, nchar(t)))
  do.call(rbind, lapply(page, function(z) {
    item <- function(n, size = 60L) {
      m <- regmatches(z, regexec(sprintf("(?i)Item %d[:.]\\s*(.{0,%d}?)\\s*(Item [0-9]{1,2}[:.(]|CUSIP|SCHEDULE|$)", n, size), z, perl = TRUE))[[1L]]
      if (length(m)) m[2L] else NA_character_
    }
    percent <- item(13L)
    if (is.na(percent) || !grepl("%", percent)) percent <- item(11L)
    name <- sub("(?i)^Reporting Persons?\\s*-?\\s*", "", sub("\\s*-?\\s*\\(Tax ID.*$", "", item(1L, 150L)), perl = TRUE)
    out <- data.frame(person = .sched_clean_name(name), sole_vote = .sched_number(item(5L)), shared_vote = .sched_number(item(6L)),
      sole_sell = .sched_number(item(7L)), shared_sell = .sched_number(item(8L)), shares = .sched_number(item(9L)),
      percent = .sched_percent(percent), person_type = NA_character_)
    # A 13D numbers the voting rows 7 to 10.
    if (!is.na(item(13L)) && grepl("%", item(13L))) {
      out[c("sole_vote", "shared_vote", "sole_sell", "shared_sell")] <- list(.sched_number(item(7L)), .sched_number(item(8L)), .sched_number(item(9L)), .sched_number(item(10L)))
      out$shares <- .sched_number(item(11L))
    }
    if (is.na(out$percent) || is.na(out$shares) || is.na(out$sole_sell)) NULL else out
  }))
}

# A 13G with no numbers on its cover page gives them in Item 4.
.sched_item_4 <- function(body) {
  t <- gsub("\\s+", " ", body)
  p <- "(?i)Amount Beneficially Owned( as of [^:]{0,40})?[:;.]?\\s*(.{1,120}?)\\s*\\(?b\\)?[.:)]?\\s*Percent of Class[:;.]?\\s*(.{1,80}?%|.{1,20})"
  m <- regmatches(t, regexec(p, t, perl = TRUE))[[1L]]
  if (!length(m)) return(NULL)
  who <- regmatches(t, regexec("(?i)Name of Persons? Filing[:.]?\\s*(.{2,120}?)\\s*(Item )?\\(?2?\\(?b\\)[.:]?", t, perl = TRUE))[[1L]]
  out <- data.frame(person = if (length(who)) .sched_clean_name(who[2L]) else NA_character_, sole_vote = NA_real_, shared_vote = NA_real_, sole_sell = NA_real_,
    shared_sell = NA_real_, shares = .sched_number(m[3L]), percent = .sched_percent(m[4L]), person_type = NA_character_)
  if (is.na(out$shares) || is.na(out$percent)) NULL else out
}

.sched_read <- function(text) {
  text <- iconv(text, "UTF-8", "ASCII", sub = " ")
  body <- sub("(?s)^.*?<TEXT>", "", sub("(?s)^.*?</(SEC|IMS)-HEADER>", "", text, perl = TRUE), perl = TRUE)
  body <- sub("(?s)</TEXT>.*$", "", body, perl = TRUE)
  new <- grepl("<FILENAME>primary_doc.xml", substr(text, 1L, 60000L), fixed = TRUE)
  x <- if (new) .sched_new_style(body)
  if (!NROW(x)) x <- .sched_old_style(body)
  if (!NROW(x)) x <- .sched_item_style(body)
  if (!NROW(x) && grepl("(?i)13G", substr(text, 1L, 3000L), perl = TRUE)) x <- .sched_item_4(body)
  if (NROW(x)) x <- x[!duplicated(x), ]
  list(rows = x, about = .sched_about(body, new), quote = if (!NROW(x)) .sched_quote(body) else NA_character_)
}

# The event date and the class of stock, from the front page.
.sched_about <- function(body, new) {
  t <- substr(gsub("\\s+", " ", body), 1L, 12000L)
  none <- list(event = as.Date(NA), title = NA_character_, cusip = NA_character_)
  if (new) {
    v <- trimws(strsplit(body, "\n", fixed = TRUE)[[1L]]); v <- v[nzchar(v)]
    k <- grep("^[0-9]{2}/[0-9]{2}/[0-9]{4}$", v)[1L]
    if (is.na(k) || k < 2L) return(none)
    cusip <- grep("^[0-9A-Z]{8,9}$", v[seq(k, min(k + 6L, length(v)))], value = TRUE)
    return(list(event = as.Date(v[k], "%m/%d/%Y"), title = substr(v[k - 1L], 1L, 120L), cusip = if (length(cusip)) cusip[1L] else NA_character_))
  }
  months <- "(January|February|March|April|May|June|July|August|September|October|November|December)"
  at <- regexpr("(?i)\\(?\\s*Date of (the )?Event", t, perl = TRUE)
  event <- as.Date(NA)
  if (at > 0L) {
    near <- substr(t, max(1L, at - 120L), at - 1L)
    long <- regmatches(near, gregexpr(paste0("(?i)", months, "\\s+[0-9]{1,2}\\s*,?\\s*[0-9]{4}"), near, perl = TRUE))[[1L]]
    short <- regmatches(near, gregexpr("[0-9]{1,2}/[0-9]{1,2}/[0-9]{2,4}", near))[[1L]]
    # Month names are matched here, so the computer's language does not matter.
    if (length(long)) {
      z <- long[length(long)]
      m <- match(substr(tolower(z), 1L, 3L), tolower(month.abb)); n <- as.integer(regmatches(z, gregexpr("[0-9]+", z))[[1L]])
      event <- tryCatch(as.Date(sprintf("%04d-%02d-%02d", n[2L], m, n[1L])), error = function(e) as.Date(NA))
    } else if (length(short)) {
      n <- as.integer(strsplit(short[length(short)], "/")[[1L]])
      if (n[3L] < 100L) n[3L] <- n[3L] + if (n[3L] > 50L) 1900L else 2000L
      event <- tryCatch(as.Date(sprintf("%04d-%02d-%02d", n[3L], n[1L], n[2L])), error = function(e) as.Date(NA))
    }
  }
  title <- regmatches(t, regexec("(?i)\\(?Name of Issuer\\)?\\s*(.{3,160}?)\\s*\\(?Title of Class", t, perl = TRUE))[[1L]]
  cusip <- regmatches(t, regexec("(?i)\\b([0-9A-Z]{3}[ -]?[0-9A-Z]{3}[ -]?[0-9A-Z]{2}[ -]?[0-9A-Z]?)\\s*\\(?CUSIP", t, perl = TRUE))[[1L]]
  if (length(cusip) < 2L) cusip <- regmatches(t, regexec("(?i)CUSIP\\s*(?:NO|NUMBER|#)?[.:#]*\\s*([0-9A-Z]{3}[ -]?[0-9A-Z]{3}[ -]?[0-9A-Z]{2}[ -]?[0-9A-Z]?)\\b", t, perl = TRUE))[[1L]]
  code <- if (length(cusip) >= 2L) toupper(gsub("[ -]", "", cusip[2L])) else NA_character_
  list(event = event, title = if (length(title) >= 2L) trimws(sub("^[\\s:;,.)]+", "", gsub("[-_=*]{2,}", " ", title[2L]), perl = TRUE)) else NA_character_,
       cusip = if (!is.na(code) && grepl("[0-9].*[0-9]", code)) code else NA_character_)
}

# No cover page with numbers: the first sentence that gives a percent of the shares.
.sched_quote <- function(body) {
  t <- gsub("\\s+", " ", body)
  p <- "(?i)[^.%]{0,250}(own|beneficial|represent|constitut|hold|held)[^%]{0,120}?[0-9.]{1,6}\\s?%[^.]{0,120}"
  from <- regexpr("(?i)Item 5", t, perl = TRUE)
  if (from > 0L) t <- substr(t, from, nchar(t))
  m <- regmatches(t, regexpr(p, t, perl = TRUE))
  if (length(m)) trimws(substr(m, 1L, 400L)) else NA_character_
}

# WRDS's CUSIP-to-SEC links hold some mistakes (a Trean filing made under Treace's number). A link that
# Compustat does not share must have one of the company's CRSP names, old or new. If none is left, all are kept.
.sched_drop_strangers <- function(con, company) {
  ciks <- company$ciks
  if (!NROW(ciks) || !NROW(company$codes)) return(ciks)
  sure <- paste(company$sure$input_index, company$sure$cik)
  links <- tryCatch(.insider_query(con, glue::glue_sql("SELECT DISTINCT left(cusip, 6) AS cusip6, cik, coname
    FROM wrdssec_common.wciklink_cusip WHERE left(cusip, 6) IN ({unique(company$codes$cusip6)*})", .con = con)), error = function(e) NULL)
  permcos <- unique(stats::na.omit(company$codes$permco))
  called <- if (length(permcos)) tryCatch(.insider_query(con, glue::glue_sql("SELECT DISTINCT permco, issuernm AS name
    FROM {DBI::SQL(getOption('wrds.crsp_stock', 'crsp_q_stock'))}.stocknames_v2 WHERE permco IN ({permcos*})", .con = con)), error = function(e) NULL)
  if (!NROW(links) || !NROW(called)) return(ciks)
  word <- function(x) sub(" .*", "", trimws(gsub("[^A-Z0-9]+", " ", sub("^THE ", "", toupper(x)))))
  start <- function(x) substr(gsub("[^A-Z0-9]", "", sub("^THE ", "", toupper(x))), 1L, 5L)
  keep <- vapply(seq_len(nrow(ciks)), function(k) {
    code <- company$codes[company$codes$input_index == ciks$input_index[k], ]
    names_ <- called$name[called$permco %in% code$permco]
    l <- links[links$cusip6 %in% code$cusip6 & as.numeric(links$cik) == as.numeric(ciks$cik[k]), ]
    paste(ciks$input_index[k], ciks$cik[k]) %in% sure || !nrow(l) ||
      any(word(l$coname) %in% word(names_)) || any(start(l$coname) %in% start(names_))
  }, NA)
  left <- tapply(keep, ciks$input_index, any)
  ciks[keep | !left[as.character(ciks$input_index)], ]
}

# SEC numbers for the companies asked about.
.sched_companies <- function(con, ask) {
  direct <- ask$id_type == "cik"
  company <- .insider_companies(con, ask[!direct, ])
  ciks <- .sched_drop_strangers(con, company)
  if (any(direct)) ciks <- rbind(ciks, data.frame(input_index = ask$input_index[direct], cik = sprintf("%010.0f", as.numeric(ask$key[direct]))))
  # Companies outside CRSP.
  left <- ask[!ask$input_index %in% ciks$input_index & ask$id_type %in% c("gvkey", "cusip6", "cusip8", "cusip9"), ]
  if (nrow(left)) {
    values <- DBI::SQL(paste(glue::glue_sql("({left$input_index}::integer, {left$id_type}::text, {left$key}::text)", .con = con), collapse = ", "))
    more <- tryCatch(.insider_query(con, glue::glue_sql("
      WITH i(input_index, kind, id) AS (VALUES {values})
      SELECT DISTINCT i.input_index, c.cik FROM i JOIN comp.company c ON c.cik IS NOT NULL AND ((i.kind = 'gvkey' AND c.gvkey = i.id)
        OR (i.kind <> 'gvkey' AND EXISTS (SELECT 1 FROM comp.security s WHERE s.gvkey = c.gvkey AND left(s.cusip, length(left(i.id, 8))) = left(i.id, 8))))",
      .con = con)), error = function(e) NULL)
    if (NROW(more)) ciks <- rbind(ciks, more)
  }
  list(ciks = unique(ciks[c("input_index", "cik")]), names = company$names)
}

# Every Schedule 13D (or 13G) about a company in a period, one row per reporting person.
get_13d <- function(ids, date = Sys.Date(), look_back = 5, start = NULL, forms = "13D", id_type = "auto",
                    con = wrds_start(reference = FALSE)) {
  forms <- toupper(gsub("[^0-9A-Za-z]", "", forms))
  if (!length(forms) || !all(forms %in% c("13D", "13G"))) stop("forms is \"13D\", \"13G\", or both: c(\"13D\", \"13G\").", call. = FALSE)
  if (identical(id_type, "cik")) {
    ask <- .insider_inputs(ids, date, look_back, start, "ticker")
    ask$id_type <- "cik"
    ask$key <- gsub("[^0-9]", "", ask$input_id); ask$valid <- nchar(ask$key) >= 1L & nchar(ask$key) <= 10L
  } else ask <- .insider_inputs(ids, date, look_back, start, id_type)
  company <- .sched_companies(con, ask[ask$valid, ])
  all_forms <- c("SC 13D", "SC 13D/A", "SCHEDULE 13D", "SCHEDULE 13D/A", "SC 13G", "SC 13G/A", "SCHEDULE 13G", "SCHEDULE 13G/A")
  want <- all_forms[sub(".*(13[DG]).*", "\\1", all_forms) %in% forms]
  ciks <- company$ciks
  list_ <- NULL
  if (nrow(ciks)) {
    list_ <- dplyr::bind_rows(lapply(split(unique(ciks$cik), ceiling(seq_along(unique(ciks$cik)) / 200)), function(b) .insider_query(con, glue::glue_sql("
      SELECT DISTINCT f.cik, f.accession, f.form, f.fdate AS filed, f.fname FROM wrdssec.wrds_forms f
      WHERE f.cik IN ({b*}) AND f.form IN ({want*}) AND f.fdate BETWEEN {min(ask$start)} AND {max(ask$date)}", .con = con))))
  }
  if (NROW(list_)) {
    list_$filed <- as.Date(list_$filed)
    list_ <- merge(ciks, list_, by = "cik")
    i <- match(list_$input_index, ask$input_index)
    list_ <- list_[list_$filed >= ask$start[i] & list_$filed <= ask$date[i], ]
    list_ <- list_[!duplicated(list_[c("input_index", "accession")]), ]
  }
  rows <- if (NROW(list_)) .sched_fetch(con, unique(list_[c("accession", "form")])) else list()
  out <- .sched_assemble(list_, rows, ask, company$names)
  attr(out, "coverage") <- transform(ask, filings = vapply(ask$input_index, function(i) length(unique(out$accession[out$input_index == i])), 1L),
    status = ifelse(!ask$valid, "not a usable ID", ifelse(!ask$input_index %in% ciks$input_index, "no SEC number found", "searched")))
  attr(out, "source") <- "WRDS copies of Schedule 13D and 13G filings (wrds_sec_search)"
  lost <- attr(out, "coverage"); lost <- lost[lost$status != "searched", ]
  if (nrow(lost)) warning("Could not search for ", paste(utils::head(lost$input_id, 5L), collapse = ", "), ". See attr(result, \"coverage\").", call. = FALSE)
  unread <- length(unique(out$accession[out$status == "not read"]))
  if (unread) message(unread, " of ", length(unique(out$accession)), " filings had no numbers that could be read. See status, quote and url.")
  out
}

.sched_fetch <- function(con, want) {
  want$table <- ifelse(startsWith(want$form, "SCHEDULE"), "filing_default", ifelse(grepl("13D", want$form), "filing_sc_13d", "filing_sc_13g"))
  if (nrow(want) > 400L) message("Reading ", nrow(want), " filings.")
  out <- list()
  for (tab in unique(want$table)) {
    a <- unique(want$accession[want$table == tab])
    for (b in split(a, ceiling(seq_along(a) / 100))) {
      x <- tryCatch(.insider_query(con, glue::glue_sql("SELECT accession, left(filing, 400000) AS filing FROM wrds_sec_search.{DBI::SQL(tab)} WHERE accession IN ({b*})",
        .con = con)), error = function(e) stop("Could not read the filing text on WRDS: ", conditionMessage(e), call. = FALSE))
      for (j in seq_len(nrow(x))) {
        got <- tryCatch(.sched_read(x$filing[j]), error = function(e) list(rows = NULL, about = NULL, quote = NA_character_))
        got$header <- .sched_header(x$filing[j])
        out[[x$accession[j]]] <- got
      }
    }
  }
  out
}

.sched_assemble <- function(list_, rows, ask, names_) {
  empty <- tibble::tibble(input_index = integer(), input_id = character(), as_of = as.Date(character()), company = character(), form = character(),
    filed = as.Date(character()), event_date = as.Date(character()), owner = character(), owner_type = character(), percent = numeric(),
    shares = numeric(), sole_vote = numeric(), shared_vote = numeric(), sole_sell = numeric(), shared_sell = numeric(), check = character(),
    status = character(), quote = character(), title = character(), cusip = character(), filer = character(), filer_cik = character(),
    accession = character(), url = character())
  if (!NROW(list_)) return(empty)
  parts <- lapply(seq_len(nrow(list_)), function(i) {
    f <- list_[i, ]
    g <- rows[[f$accession]]
    # The company itself may be the owner, filing about another company.
    subject <- g$header$subject$cik
    if (length(subject) && !any(as.numeric(subject) %in% as.numeric(f$cik))) return(NULL)
    r <- if (NROW(g$rows)) g$rows else data.frame(person = NA_character_, sole_vote = NA_real_, shared_vote = NA_real_, sole_sell = NA_real_,
      shared_sell = NA_real_, shares = NA_real_, percent = NA_real_, person_type = NA_character_)
    # A lone page whose name could not be read: the SEC header names the filer.
    if (nrow(r) == 1L && is.na(r$person) && length(unique(g$header$filer$name)) == 1L) r$person <- g$header$filer$name[1L]
    pick <- function(v, none) if (is.null(v) || !length(v)) none else v
    tibble::tibble(input_index = f$input_index, input_id = ask$input_id[match(f$input_index, ask$input_index)],
      as_of = ask$date[match(f$input_index, ask$input_index)], company = pick(g$header$subject$name[1L], NA_character_), form = f$form, filed = f$filed,
      event_date = pick(g$about$event, as.Date(NA)), owner = r$person, owner_type = r$person_type, percent = r$percent, shares = r$shares,
      sole_vote = r$sole_vote, shared_vote = r$shared_vote, sole_sell = r$sole_sell, shared_sell = r$shared_sell, check = NA_character_,
      status = if (is.null(g)) "text not on WRDS" else if (NROW(g$rows)) "read" else "not read", quote = pick(g$quote, NA_character_),
      title = pick(g$about$title, NA_character_), cusip = pick(g$about$cusip, NA_character_),
      filer = paste(unique(g$header$filer$name), collapse = "; "), filer_cik = paste(sort(unique(g$header$filer$cik)), collapse = "; "),
      accession = f$accession, url = paste0("https://www.sec.gov/Archives/", f$fname))
  })
  out <- dplyr::bind_rows(empty, parts)
  if (!nrow(out)) return(empty)
  out <- .sched_check(out)
  out[order(out$input_index, -as.integer(out$filed), out$accession, -ifelse(is.na(out$percent), -1, out$percent)), ]
}

# Do the numbers on a page agree with each other?
.sched_check <- function(out) {
  vote <- rowSums(out[c("sole_vote", "shared_vote")], na.rm = TRUE)
  sell <- rowSums(out[c("sole_sell", "shared_sell")], na.rm = TRUE)
  known <- !is.na(out$sole_vote) | !is.na(out$shared_vote)
  fill <- is.na(out$shares) & known & pmax(vote, sell) > 0
  out$shares[fill] <- pmax(vote, sell)[fill]
  # Filers write these rows in many ways. Only a total that matches no row and no sum is doubtful.
  like <- sapply(c(list(vote, sell), as.list(out[c("sole_vote", "shared_vote", "sole_sell", "shared_sell")])),
    function(v) !is.na(v) & abs(v - out$shares) <= 0.02 * pmax(out$shares, 1))
  off <- !fill & known & !is.na(out$shares) & rowSums(matrix(like, nrow = nrow(out)), na.rm = TRUE) == 0
  # Shares divided by percent gives the size of the class. It should match nearby filings about the same stock.
  size <- ifelse(out$percent >= 1 & out$shares > 0, 100 * out$shares / out$percent, NA)
  odd <- rep(FALSE, nrow(out))
  for (i in unique(out$input_index)) {
    w <- which(out$input_index == i & !is.na(size))
    for (j in w) {
      near <- w[abs(as.integer(out$filed[w] - out$filed[j])) <= 550L]
      # One value per filing, so a long group filing does not outvote the rest.
      per <- tapply(size[near], out$accession[near], stats::median)
      if (length(per) >= 3L) odd[j] <- size[j] / stats::median(per) > 3 || size[j] / stats::median(per) < 1 / 3
    }
  }
  say <- ifelse(is.na(out$percent) | is.na(out$shares), "a number is missing",
    ifelse(odd, "percent and shares do not fit nearby filings", ifelse(off, "votes do not add up to the shares",
      ifelse(fill, "share total added up from votes", "ok"))))
  out$check <- ifelse(out$status == "read", say, NA_character_)
  out
}

# Who held more than 5% on a date: each filer's newest report.
owners_13d <- function(ids, date = Sys.Date(), look_back = 15, start = NULL, forms = "13D", id_type = "auto",
                       con = wrds_start(reference = FALSE)) {
  x <- get_13d(ids, date, look_back, start, forms, id_type, con)
  ask <- attr(x, "coverage")
  out <- dplyr::bind_rows(lapply(split(seq_len(nrow(x)), x$input_index), function(w) .sched_newest(x[w, ])))
  if (!nrow(out)) out <- .sched_newest(x[0, ])
  out <- out[order(out$input_index, -ifelse(is.na(out$percent), -1, out$percent)), ]
  attr(out, "filings") <- x
  attr(out, "coverage") <- ask
  attr(out, "source") <- attr(x, "source")
  out
}

# Shares the members hold alone. One member's shares may repeat another's, or add up to it.
.sched_separate <- function(r) {
  sole <- pmax(r$sole_vote, r$sole_sell, na.rm = TRUE)
  ok <- !is.na(sole) & sole > 0 & !duplicated(paste(r$owner, sole)) & !(duplicated(sole) & !r$owner_type %in% "IN")
  sole <- sort(sole[ok], decreasing = TRUE)
  if (length(sole) < 2L) return(sum(sole))
  rest <- sole[-1L]
  rest <- rest[rest < 0.9 * sole[1L]]
  if (abs(sum(rest) / sole[1L] - 1) < 0.1) rest <- numeric()
  sole[1L] + sum(rest)
}

.sched_newest <- function(x) {
  none <- tibble::tibble(input_index = integer(), input_id = character(), as_of = as.Date(character()), company = character(), owner = character(),
    percent = numeric(), percent_at_most = numeric(), shares = numeric(), current = logical(), people = integer(), members = character(), form = character(),
    filed = as.Date(character()), event_date = as.Date(character()), years_old = numeric(), check = character(), note = character(),
    title = character(), cusip = character(), filer_cik = character(), accession = character(), url = character())
  if (!nrow(x)) return(none)
  f <- x[!duplicated(x$accession), c("accession", "filed", "filer_cik", "status")]
  # Filings that share a filer are one owner's.
  team <- seq_len(nrow(f)); who <- strsplit(f$filer_cik, "; ", fixed = TRUE)
  by <- split(rep(seq_along(who), lengths(who)), unlist(who))
  repeat {
    old <- team
    for (g in by) team[g] <- min(team[g])
    if (identical(old, team)) break
  }
  res <- dplyr::bind_rows(lapply(split(seq_len(nrow(f)), team), function(g) {
    g <- g[order(f$filed[g], f$accession[g], decreasing = TRUE)]
    good <- g[f$accession[g] %in% x$accession[!is.na(x$percent)]]
    top <- if (length(good)) good[1L] else g[1L]
    r <- x[x$accession == f$accession[top], ]
    # A filing can have pages for more than one class; people in it overlap. The largest is the least the group holds.
    k <- which.max(ifelse(is.na(r$percent), -1, r$percent))
    size <- if (isTRUE(r$percent[k] > 0)) 100 * r$shares[k] / r$percent[k] else NA
    most <- if (is.na(r$percent[k])) NA_real_ else min(100, max(r$percent[k], if (!is.na(size)) 100 * .sched_separate(r) / size, na.rm = TRUE))
    note <- c(if (top != g[1L]) paste0(sum(f$filed[g] > f$filed[top] | seq_along(g) < match(top, g)), " newer filing(s) without numbers"),
      if (isTRUE(most > r$percent[k] * 1.02 + 0.05)) "members may hold shares separately; see percent_at_most",
      if (isTRUE(r$percent[k] < 5)) "below 5%")
    tibble::tibble(r[k, c("input_index", "input_id", "as_of", "company", "owner")], percent = r$percent[k], percent_at_most = most, shares = r$shares[k],
      people = length(unique(stats::na.omit(r$owner))), members = paste(unique(stats::na.omit(r$owner)), collapse = "; "), form = r$form[k], filed = r$filed[k],
      event_date = r$event_date[k], years_old = round(as.numeric(r$as_of[k] - r$filed[k]) / 365.25, 1), check = r$check[k],
      note = if (length(note)) paste(note, collapse = "; ") else NA_character_, r[k, c("title", "cusip", "filer_cik", "accession", "url")])
  }))
  # The same person in another filer's newer report.
  plain <- function(v) gsub("[^A-Z0-9]", "", toupper(v))
  res <- res[order(res$filed, decreasing = TRUE), ]
  people <- lapply(strsplit(res$members, "; ", fixed = TRUE), plain)
  res$current <- ifelse(is.na(res$percent), NA, res$percent >= 5)
  for (i in seq_len(nrow(res))[-1L]) for (j in seq_len(i - 1L)) {
    both <- intersect(people[[i]], people[[j]])
    if (any(nchar(both) >= 6L)) {
      res$current[i] <- FALSE
      res$note[i] <- paste(c(stats::na.omit(res$note[i]), paste0("a member also appears in a newer filing: ", res$owner[j])), collapse = "; ")
      break
    }
  }
  dplyr::bind_rows(none, res)
}
