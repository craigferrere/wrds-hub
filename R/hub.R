wrds_hub_path <- function(...) file.path(getOption("wrds.hub"), ...)

wrds_load_tools <- function() {
  if (isTRUE(.GlobalEnv$.wrds_session$tools_loaded)) return(invisible(NULL))
  # data.table goes first so dplyr's first(), last() and between() win.
  packages <- c("data.table", "DBI", "RPostgres", "keyring", "lubridate", "purrr",
                "tidyr", "readr", "tibble", "glue", "dbplyr", "dplyr", "wrds")
  missing <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
  if (length(missing)) stop("Missing packages: ", paste(missing, collapse = ", "),
                            ". Run wrds-hub/scripts/install.R in this R library.", call. = FALSE)
  for (p in packages) suppressPackageStartupMessages(library(p, character.only = TRUE))
  # Helpers listed by wrds_help(). Left out: wrds.R (repeats the CRAN package and
  # has an old folder path), file_helpers.R, and the empty matching and plot files.
  # The public copy keeps them in the hub's own functions/ folder; locally they sit beside the hub.
  helpers <- wrds_hub_path("functions")
  if (!dir.exists(helpers)) helpers <- file.path(dirname(wrds_hub_path()), "functions")
  for (f in c("data_helpers.R", "quarter_helpers.R", "date_matching_helpers.R",
              "event_study_helpers.R", "table_helpers.R", "wrds_ownership_helpers.R")) {
    sys.source(file.path(helpers, f), envir = .GlobalEnv)
  }
  .GlobalEnv$.wrds_session$tools_loaded <- TRUE
  invisible(packages)
}

wrds_start <- function(reference = TRUE) {
  # The shortcut passes a test of the current connection. Evaluate it before
  # connecting changes that state (R otherwise evaluates arguments lazily).
  force(reference)
  wrds_load_tools()
  con <- .GlobalEnv$.wrds_session$connection
  if (is.null(con) || !isTRUE(tryCatch(DBI::dbIsValid(con), error = function(e) FALSE))) {
    keys <- getOption("wrds.credential_keys", c("wrds_username", "wrds_password"))
    # Use the existing personal Keychain services; no migration or credential copies.
    con <- wrds::wrds_connect(user_key = keys[[1L]], password_key = keys[[2L]])
    .GlobalEnv$.wrds_session$connection <- con
    message("Connected to WRDS.")
  }
  if (reference) wrds_help()
  invisible(con)
}

wrds_stop <- function() {
  con <- .GlobalEnv$.wrds_session$connection
  if (!is.null(con) && isTRUE(tryCatch(DBI::dbIsValid(con), error = function(e) FALSE))) {
    DBI::dbDisconnect(con)
  }
  .GlobalEnv$.wrds_session$connection <- NULL
  invisible(NULL)
}

wrds_catalog_refresh <- function(con = wrds_start(reference = FALSE), schemas = NULL) {
  # PostgreSQL catalogs include comments and materialized views. No COUNT(*) or data pulls.
  sql <- paste(
    "SELECT n.nspname AS schema_name, c.relname AS table_name,",
    "CASE c.relkind WHEN 'r' THEN 'table' WHEN 'v' THEN 'view'",
    "WHEN 'm' THEN 'materialized view' WHEN 'p' THEN 'partitioned table'",
    "ELSE 'foreign table' END AS table_type,",
    "obj_description(c.oid, 'pg_class') AS table_description,",
    "a.attname AS column_name, a.attnum AS ordinal_position,",
    "format_type(a.atttypid, a.atttypmod) AS data_type,",
    "col_description(c.oid, a.attnum) AS column_description",
    "FROM pg_catalog.pg_class c JOIN pg_catalog.pg_namespace n ON n.oid = c.relnamespace",
    "JOIN pg_catalog.pg_attribute a ON a.attrelid = c.oid",
    "WHERE c.relkind IN ('r','v','m','p','f') AND a.attnum > 0 AND NOT a.attisdropped",
    "AND n.nspname NOT IN ('pg_catalog','information_schema') AND n.nspname NOT LIKE 'pg_toast%'",
    "AND n.nspname NOT LIKE 'pg_temp%'",
    "AND has_schema_privilege(n.oid, 'USAGE') AND has_table_privilege(c.oid, 'SELECT')")
  if (!is.null(schemas)) {
    if (!length(schemas)) stop("schemas must be NULL or a nonempty character vector.")
    sql <- paste0(sql, " AND n.nspname IN (",
                  paste(DBI::dbQuoteString(con, schemas), collapse = ","), ")")
  }
  columns <- DBI::dbGetQuery(con, paste(sql, "ORDER BY 1, 2, 6"))
  if (!nrow(columns)) stop("No accessible columns returned; existing catalog kept.")
  columns$retrieved_at_utc <- format(Sys.time(), tz = "UTC", usetz = TRUE)
  tables <- unique(columns[c("schema_name", "table_name", "table_type", "table_description", "retrieved_at_utc")])
  snapshot <- list(tables = tables, columns = columns,
                   scope = if (is.null(schemas)) "all accessible schemas" else schemas)
  # Archive successful refreshes before updating latest files.
  stamp <- format(Sys.time(), "%Y%m%dT%H%M%S", tz = "UTC")
  saveRDS(snapshot, wrds_hub_path("catalog", "snapshots", paste0(stamp, ".rds")))
  saveRDS(snapshot, wrds_hub_path("catalog", "latest.rds"))
  utils::write.csv(tables, wrds_hub_path("catalog", "tables.csv"), row.names = FALSE, na = "")
  utils::write.csv(columns, wrds_hub_path("catalog", "columns.csv"), row.names = FALSE, na = "")
  wrds_research_index(snapshot)
  message("Saved ", nrow(tables), " tables and ", nrow(columns), " columns. Scope: ",
          paste(snapshot$scope, collapse = ", "), ".")
  invisible(snapshot)
}

wrds_catalog <- function() {
  path <- wrds_hub_path("catalog", "latest.rds")
  if (!file.exists(path)) stop("No live catalog saved yet. Connect, then run wrds_catalog_refresh().",
                               call. = FALSE)
  readRDS(path)
}

wrds_research_index <- function(snapshot = wrds_catalog()) {
  schemas <- readLines(wrds_hub_path("config", "research-schemas.txt"), warn = FALSE)
  schemas <- schemas[nzchar(schemas) & !startsWith(schemas, "#")]
  selected <- list(
    tables = snapshot$tables[snapshot$tables$schema_name %in% schemas, , drop = FALSE],
    columns = snapshot$columns[snapshot$columns$schema_name %in% schemas, , drop = FALSE],
    scope = intersect(schemas, snapshot$tables$schema_name))
  saveRDS(selected, wrds_hub_path("catalog", "research.rds"))
  for (what in c("tables", "columns")) {
    utils::write.csv(selected[[what]], wrds_hub_path("catalog", paste0("research-", what, ".csv")),
                     row.names = FALSE, na = "")
  }
  invisible(selected)
}

wrds_search <- function(pattern, what = c("columns", "tables"), regex = FALSE,
                        scope = c("research", "all")) {
  what <- match.arg(what)
  scope <- match.arg(scope)
  research <- wrds_hub_path("catalog", "research.rds")
  x <- if (scope == "research" && file.exists(research)) readRDS(research)[[what]] else wrds_catalog()[[what]]
  fields <- intersect(c("schema_name", "table_name", "table_description", "column_name", "column_description"), names(x))
  keep <- Reduce(`|`, lapply(x[fields], function(v) {
    v[is.na(v)] <- ""
    grepl(if (regex) pattern else tolower(pattern), if (regex) v else tolower(v),
          ignore.case = regex, fixed = !regex)
  }))
  tibble::as_tibble(x[keep, , drop = FALSE])
}

wrds_columns <- function(schema, table) {
  x <- wrds_catalog()$columns
  tibble::as_tibble(x[x$schema_name == schema & x$table_name == table, , drop = FALSE])
}
