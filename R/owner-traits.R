# What kind of owner is this?
#
#   owner_breadth("2024-12-31")    how many companies each owner family held, by index
#   owner_horizon("2024-12-31")    short-, medium- or long-term, from 13F trading

.owner_query <- function(con, sql) DBI::dbGetQuery(con, sql)
.owner_cache <- new.env()

.owner_quarter <- function(date) {
  date <- .wrds_index_date(date)
  .wrds_owner_quarter(date)
}

# Owners FactSet has not given a parent. Checked by hand on December 2, 2026.
.owner_family_fixes <- c("1308KH-E" = "002FYS-E", # Vanguard Capital Management LLC
                         "11XJ6H-E" = "002FYS-E") # Vanguard Portfolio Management LLC

# One row per reporting owner: its family and how the family was found.
.owner_families <- function(con, quarter) {
  key <- paste("family", quarter)
  saved <- get0(key, envir = .owner_cache, inherits = FALSE)
  if (!is.null(saved)) return(saved)
  # FactSet's parent is today's parent. It has no history.
  x <- .owner_query(con, glue::glue_sql("
    WITH o AS (SELECT DISTINCT factset_entity_id FROM factset_own.own_inst_13f_detail_eq
               WHERE report_date = {quarter} AND adj_holding > 0)
    SELECT o.factset_entity_id AS owner_id, e.entity_proper_name AS owner_name,
           s.fs_ultimate_parent_entity_id AS parent, r.fs_ultimate_parent_entity_id AS rollup_parent,
           c.factset_rollup_entity_id AS rollup_id
    FROM o LEFT JOIN factset_common.sym_entity e USING (factset_entity_id)
    LEFT JOIN factset_common.edm_standard_entity_structure s USING (factset_entity_id)
    LEFT JOIN factset_own.own_ent_13f_combined_inst c ON c.factset_filer_entity_id = o.factset_entity_id
    LEFT JOIN factset_common.edm_standard_entity_structure r ON r.factset_entity_id = c.factset_rollup_entity_id", .con = con))
  x <- x[!duplicated(x$owner_id), ]
  if (!nrow(x)) return(x)
  x$family_id <- x$parent
  x$family_basis <- ifelse(is.na(x$parent), NA, "FactSet parent")
  fix <- unname(.owner_family_fixes[x$owner_id])
  open <- is.na(x$family_id) & !is.na(fix)
  x$family_id[open] <- fix[open]; x$family_basis[open] <- "checked by hand"
  open <- is.na(x$family_id) & !is.na(x$rollup_parent)
  x$family_id[open] <- x$rollup_parent[open]; x$family_basis[open] <- "FactSet rollup"
  # "T. Rowe Price Associates (13F Subfiler)": use the parent of the same name without the note.
  open <- which(is.na(x$family_id) & grepl("\\([^)]*(subfiler|breakout)[^)]*\\)", x$owner_name, ignore.case = TRUE))
  if (length(open)) {
    plain <- gsub("[^a-z0-9]", "", tolower(sub("\\s*\\([^)]*\\)\\s*$", "", x$owner_name[open])))
    same <- .owner_query(con, glue::glue_sql("
      SELECT regexp_replace(lower(e.entity_proper_name), '[^a-z0-9]', '', 'g') AS name, s.fs_ultimate_parent_entity_id AS parent
      FROM factset_common.edm_standard_entity e JOIN factset_common.edm_standard_entity_structure s USING (factset_entity_id)
      WHERE regexp_replace(lower(e.entity_proper_name), '[^a-z0-9]', '', 'g') IN ({unique(plain)*}) GROUP BY 1, 2", .con = con))
    same <- same[!same$name %in% same$name[duplicated(same$name)], ] # one parent only
    found <- same$parent[match(plain, same$name)]
    x$family_id[open] <- found
    x$family_basis[open] <- ifelse(is.na(found), NA, "same name")
  }
  open <- is.na(x$family_id)
  x$family_id[open] <- x$owner_id[open]; x$family_basis[open] <- "on its own"
  # A government is not an owner family: CalPERS and CalSTRS run their money separately.
  # Use FactSet's smaller grouping instead. Texas is marked by its industry code.
  gov <- .owner_query(con, glue::glue_sql("SELECT factset_entity_id AS gov FROM factset_common.edm_standard_entity
    WHERE factset_entity_id IN ({unique(x$family_id)*}) AND (entity_type = 'GOV' OR primary_sic_code::text LIKE '91%')", .con = con))$gov
  apart <- x$family_id %in% gov
  x$family_id[apart] <- ifelse(is.na(x$rollup_id[apart]), x$owner_id[apart], x$rollup_id[apart])
  x$family_basis[apart] <- "split from government"
  names_ <- .owner_query(con, glue::glue_sql("SELECT factset_entity_id AS id, entity_proper_name AS name
    FROM factset_common.edm_standard_entity WHERE factset_entity_id IN ({unique(x$family_id)*})", .con = con))
  x$family_name <- names_$name[match(x$family_id, names_$id)]
  # Some groupings have no name in FactSet; use the first owner's.
  open <- is.na(x$family_name)
  x$family_name[open] <- x$owner_name[match(x$family_id[open], x$family_id)]
  x$family_name[is.na(x$family_name)] <- x$family_id[is.na(x$family_name)] # never named by FactSet
  x <- tibble::as_tibble(x[c("owner_id", "owner_name", "family_id", "family_name", "family_basis")])
  assign(key, x, envir = .owner_cache)
  x
}

# Companies held by each owner family, in total and in each index.
owner_breadth <- function(date, index = c("sp500", "russell1000", "russell2000"), con = wrds_start(reference = FALSE)) {
  index <- unique(.wrds_index_check(index))
  quarter <- .owner_quarter(date)
  before <- .wrds_shift_quarter(quarter, -1)
  counts <- .owner_query(con, glue::glue_sql("SELECT report_date, count(DISTINCT factset_entity_id)::integer AS n
    FROM factset_own.own_inst_13f_detail_eq WHERE report_date IN ({c(quarter, before)*}) GROUP BY 1", .con = con))
  n <- counts$n[match(as.character(c(quarter, before)), as.character(as.Date(counts$report_date)))]
  if (is.na(n[1L])) stop("No 13F reports for ", quarter, ".", call. = FALSE)
  if (!is.na(n[2L]) && n[1L] < 0.8 * n[2L]) {
    stop("13F reports for ", quarter, " are still arriving: ", n[1L], " owners so far, ", n[2L],
         " the quarter before. Use an earlier quarter.", call. = FALSE)
  }
  members <- do.call(rbind, lapply(index, function(i) .wrds_index_one(con, i, quarter)))
  members <- members[!is.na(members$permco), ]
  size <- vapply(index, function(i) length(unique(members$permco[members$index == i])), integer(1L))
  families <- .owner_families(con, quarter)
  flags <- unique(members[c("index", "permco")])
  held_key <- paste("held", quarter)
  held <- get0(held_key, envir = .owner_cache, inherits = FALSE)
  if (is.null(held)) {
    message("Reading all 13F holdings for ", quarter, "; about a minute the first time.")
    held <- .owner_query(con, .owner_holdings_sql(con, quarter))
    assign(held_key, held, envir = .owner_cache)
  }
  held$family_id <- families$family_id[match(held$owner_id, families$owner_id)]
  held <- unique(held[c("family_id", "permco")])
  out <- data.frame(family_id = unique(families$family_id))
  count <- function(rows) as.integer(tabulate(match(rows$family_id, out$family_id), nrow(out)))
  out$companies <- count(held)
  for (i in index) {
    out[[i]] <- count(held[held$permco %in% flags$permco[flags$index == i], ])
    out[[paste0(i, "_percent")]] <- round(100 * out[[i]] / size[[i]], 1)
  }
  out$owners <- as.integer(tabulate(match(families$family_id, out$family_id), nrow(out)))
  out$family_name <- families$family_name[match(out$family_id, families$family_id)]
  out$quarter <- quarter
  out <- out[order(-out$companies, out$family_name), ]
  out <- tibble::as_tibble(out[c("quarter", "family_id", "family_name", "owners", "companies",
                                 setdiff(names(out), c("quarter", "family_id", "family_name", "owners", "companies")))])
  attr(out, "families") <- families
  attr(out, "index_size") <- size
  attr(out, "source") <- paste0("FactSet 13F holdings for ", quarter, "; families use today's FactSet parent")
  out
}

# One row per owner and company. FactSet stocks are linked to CRSP by the CUSIP in use that day.
.owner_holdings_sql <- function(con, quarter) {
  stock <- DBI::SQL(getOption("wrds.crsp_stock", "crsp_q_stock"))
  glue::glue_sql("
    WITH link AS (
      SELECT DISTINCT c.fsym_id, n.permco FROM factset_common.sym_cusip_hist c
      JOIN {stock}.stocknames_v2 n ON n.cusip = left(c.cusip, 8)
       AND {quarter} BETWEEN n.namedt AND n.nameenddt
      WHERE c.start_date <= {quarter} AND (c.end_date IS NULL OR c.end_date >= {quarter}))
    SELECT DISTINCT h.factset_entity_id AS owner_id, link.permco
    FROM factset_own.own_inst_13f_detail_eq h JOIN link USING (fsym_id)
    WHERE h.report_date = {quarter} AND h.adj_holding > 0", .con = con)
}

# Cox, Mondino and Thomas (2019), 69 Duke L.J. 503, 559-64, using the turnover measure
# of Agarwal, Fos and Jiang (2013). Each quarter: the smaller of purchases and sales, at
# the average of the two quarter-end prices, divided by the average portfolio value.
# Four quarters are compounded into a yearly rate.
owner_horizon <- function(date, managers = NULL, con = wrds_start(reference = FALSE)) {
  quarter <- .owner_quarter(date)
  if (!is.null(managers)) {
    managers <- unique(suppressWarnings(as.numeric(managers)))
    if (!length(managers) || anyNA(managers)) stop("managers must be manager numbers from get_owners().", call. = FALSE)
  }
  ends <- .wrds_shift_quarter(quarter, -4:0)
  if (is.null(managers)) message("Measuring every manager's trading; this takes a few minutes the first time.")
  steps <- lapply(1:4, function(k) .owner_turnover_step(con, ends[k], ends[k + 1L], managers))
  names(steps) <- as.character(ends[-1L])
  base <- steps[[4L]]
  if (!nrow(base)) stop("No 13F holdings for ", quarter, ".", call. = FALSE)
  # Managers reporting in this quarter.
  ids <- base$mgrno[base$v1 > 0 & base$n1 > 0]
  rates <- vapply(steps, function(s) {
    i <- match(ids, s$mgrno)
    ok <- !is.na(i) & s$v0[i] > 0 & s$v1[i] > 0
    ifelse(ok, pmin(s$buy[i], s$sell[i]) / ((s$v0[i] + s$v1[i]) / 2), NA_real_)
  }, numeric(length(ids)))
  rates <- matrix(rates, nrow = length(ids))
  quarters_used <- rowSums(!is.na(rates))
  turnover <- ifelse(quarters_used == 4L, apply(1 + rates, 1L, prod) - 1, NA_real_)
  out <- tibble::tibble(quarter = quarter, manager_number = ids,
    manager_name = base$mgrname[match(ids, base$mgrno)],
    turnover = turnover,
    horizon = ifelse(is.na(turnover), NA_character_, ifelse(turnover > 1, "short", ifelse(turnover < 0.33, "long", "medium"))),
    quarters_used = as.integer(quarters_used),
    stocks = base$n1[match(ids, base$mgrno)], portfolio_value = base$v1[match(ids, base$mgrno)])
  out <- out[order(-out$portfolio_value), ]
  attr(out, "source") <- paste0("13F (tr_13f) for ", ends[1L], " to ", quarter, " with CRSP prices; Cox-Mondino-Thomas cutoffs 0.33 and 1")
  # A bad quarter anywhere in the year affects the result.
  .wrds_warn_known_gaps(setdiff(as.character(ends), if (is.null(managers)) as.character(quarter)))
  # The slower check covers this quarter only. Neither check stops the function.
  if (is.null(managers)) .wrds_warn_missing_owners(con, quarter)
  out
}

.owner_turnover_step <- function(con, q0, q1, managers) {
  key <- paste("turnover", q0, q1)
  saved <- get0(key, envir = .owner_cache, inherits = FALSE)
  if (!is.null(saved)) return(if (is.null(managers)) saved else saved[saved$mgrno %in% managers, ])
  out <- .owner_query(con, .owner_turnover_sql(con, q0, q1, managers))
  out <- as.data.frame(out)
  for (column in c("v0", "v1", "buy", "sell", "n1")) {
    out[[column]] <- as.numeric(out[[column]])
    out[[column]][is.na(out[[column]])] <- 0
  }
  if (is.null(managers)) assign(key, out, envir = .owner_cache)
  out
}

.owner_turnover_sql <- function(con, q0, q1, managers) {
  stock <- DBI::SQL(getOption("wrds.crsp_stock", "crsp_q_stock"))
  only <- if (is.null(managers)) DBI::SQL("") else glue::glue_sql("AND mgrno IN ({managers*})", .con = con)
  # Prices and splits from the last trading day of the quarter.
  # Shares and prices are put on the same split basis before they are compared.
  held <- function(q) glue::glue_sql("
    SELECT h.mgrno, n.permno, sum(h.shares) AS shares
    FROM (SELECT DISTINCT ON (mgrno) mgrno, mgrname, fdate FROM tr_13f.s34type1
          WHERE rdate = {q} AND fdate IS NOT NULL {only} ORDER BY mgrno, fdate, mgrname NULLS LAST) m
    JOIN tr_13f.s34type3 h ON h.mgrno = m.mgrno AND h.fdate = m.fdate AND h.shares > 0
    JOIN (SELECT DISTINCT cusip, permno FROM {stock}.stocknames_v2 WHERE {q} BETWEEN namedt AND nameenddt) n ON n.cusip = h.cusip
    GROUP BY 1, 2", .con = con)
  price <- function(q) glue::glue_sql("
    SELECT permno, mthprc AS p, mthcumfacshr AS f FROM {stock}.msf_v2
    WHERE mthcaldt = (SELECT max(mthcaldt) FROM {stock}.msf_v2 WHERE mthcaldt <= {q}) AND mthprc > 0 AND mthcumfacshr > 0
      AND mthdelflg = 'N'", .con = con)
  glue::glue_sql("
    WITH a AS ({held(q0)}), b AS ({held(q1)}), pa AS ({price(q0)}), pb AS ({price(q1)}),
    names AS (SELECT DISTINCT ON (mgrno) mgrno, mgrname FROM tr_13f.s34type1
              WHERE rdate = {q1} AND fdate IS NOT NULL {only} ORDER BY mgrno, fdate, mgrname NULLS LAST),
    j AS (SELECT coalesce(a.mgrno, b.mgrno) AS mgrno, coalesce(a.permno, b.permno) AS permno,
            coalesce(a.shares, 0) AS s0, coalesce(b.shares, 0) AS s1 FROM a FULL JOIN b USING (mgrno, permno)),
    k AS (SELECT j.mgrno, j.s0 * pa.p AS held0, j.s1 * pb.p AS held1,
            -- earlier shares in the later quarter's split terms
            j.s0 * coalesce(pa.f / pb.f, 1) AS s0adj, j.s1,
            coalesce((pa.p * pb.f / pa.f + pb.p) / 2, pb.p, pa.p) AS avg_price
          FROM j LEFT JOIN pa USING (permno) LEFT JOIN pb USING (permno))
    SELECT k.mgrno, n.mgrname, sum(held0) AS v0, sum(held1) AS v1,
      sum(greatest(s1 - s0adj, 0) * avg_price) AS buy, sum(greatest(s0adj - s1, 0) * avg_price) AS sell,
      count(*) FILTER (WHERE s1 > 0) AS n1
    FROM k LEFT JOIN names n USING (mgrno) GROUP BY 1, 2", .con = con)
}
