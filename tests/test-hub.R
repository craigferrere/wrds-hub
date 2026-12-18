# Run from research-tools. Synthetic tests never access Keychain or WRDS.
source("wrds-hub/R/startup.R")
hub <- getOption("wrds.hub")
stopifnot(bindingIsActive("wrds", .GlobalEnv), is.null(.wrds_session$connection))
stopifnot(!"package:wrds" %in% search())

# Test the bare shortcut and assignment without a database or authentication.
original_start <- wrds_start
starts <- 0L
wrds_start <- function(reference = TRUE) {
  starts <<- starts + 1L
  if (is.null(.wrds_session$connection)) .wrds_session$connection <- "fake-connection"
  invisible(.wrds_session$connection)
}
stopifnot(identical(wrds, "fake-connection"), identical(wrds, "fake-connection"), starts == 2L)
wrds <- "replacement"
stopifnot(identical(.wrds_session$connection, "replacement"))
wrds_start <- original_start
.wrds_session$connection <- NULL
source("wrds-hub/R/startup.R")
stopifnot(bindingIsActive("wrds", .GlobalEnv), is.null(.wrds_session$connection))

# Offline search: literal punctuation, NA comments, regex and column filtering.
fixture <- tempfile("wrds-hub-test-")
dir.create(file.path(fixture, "catalog"), recursive = TRUE)
columns <- data.frame(schema_name = c("comp", "iss", "iss"),
                      table_name = c("funda", "directors", "votes"),
                      column_name = c("at", "director_id", "vote.total"),
                      column_description = c(NA, "Board member", "Votes cast"))
tables <- unique(columns[c("schema_name", "table_name")])
saveRDS(list(columns = columns, tables = tables), file.path(fixture, "catalog", "latest.rds"))
options(wrds.hub = fixture)
dir.create(file.path(fixture, "config"))
writeLines("iss", file.path(fixture, "config", "research-schemas.txt"))
focused <- wrds_research_index()
stopifnot(nrow(focused$tables) == 2L, nrow(focused$columns) == 2L,
          nrow(wrds_search("comp")) == 0L,
          nrow(wrds_search("comp", scope = "all")) == 1L)
unlink(file.path(fixture, "catalog", "research.rds"))
stopifnot(nrow(wrds_search("BOARD")) == 1L,
          nrow(wrds_search("vote.total")) == 1L,
          nrow(wrds_search("director|vote", regex = TRUE)) == 2L,
          nrow(wrds_search("ISS", what = "tables")) == 2L,
          nrow(wrds_columns("comp", "funda")) == 1L,
          nrow(wrds_columns("absent", "absent")) == 0L)
unlink(file.path(fixture, "catalog", "latest.rds"))
stopifnot(inherits(try(wrds_catalog(), silent = TRUE), "try-error"))
unlink(fixture, recursive = TRUE)
options(wrds.hub = hub)

# Tools load once; all expected helpers and package APIs resolve.
wrds_load_tools()
stopifnot(all(vapply(c("normalize_cusip8", "qend", "pull_tfn_first_vintage_holdings"),
                     exists, logical(1), mode = "function")),
          all(c("get_table", "get_compustat", "link_ccm") %in% getNamespaceExports("wrds")))
wrds_stop()
stopifnot(is.null(.wrds_session$connection))
cat("PASS: startup, bare shortcut, assignment, re-source, offline search, missing catalog, package/helper loading.\n")
