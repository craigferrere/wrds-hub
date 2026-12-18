# Run inside an renv project to install into that project's active library.
packages <- c("wrds", "DBI", "RPostgres", "keyring", "dplyr", "dbplyr", "tidyr",
              "readr", "tibble", "lubridate", "purrr", "glue", "data.table")
missing <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) install.packages(missing, repos = "https://cloud.r-project.org")
