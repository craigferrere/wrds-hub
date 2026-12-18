# In an interactive session, type: wrds
# In a script, explicitly load the hub (do not rely on interactive startup):
# source("/absolute/path/to/research-tools/wrds-hub/R/startup.R")
con <- wrds_start()

# Refresh metadata when you need it, rather than at every login.
wrds_catalog_refresh(con)
wrds_search("director")
wrds_search("vote")
wrds_search("boardex", what = "tables")
wrds_columns("comp", "funda")

# Apply filters and select columns on WRDS before collecting locally.
fundamentals <- wrds::get_compustat(con, lazy = TRUE) |>
  dplyr::filter(fyear >= 2020, fyear <= 2024) |>
  dplyr::select(gvkey, datadate, fyear, at, lt, sale) |>
  dplyr::collect()

# For linkage research, inspect raw history; preserve open-ended intervals.
links <- wrds::get_table(con, "crsp", "ccmxpf_lnkhist") |>
  dplyr::filter(linktype %in% c("LC", "LU"), linkprim %in% c("P", "C")) |>
  dplyr::select(gvkey, lpermno, linkdt, linkenddt, linktype, linkprim) |>
  dplyr::collect()
# In a subsequent join, match the observation date to linkdt and linkenddt;
# an NA linkenddt is open-ended. Check overlapping matches before aggregation.

# Keep project-specific extracts in the project's data_raw/ directory.
# saveRDS(fundamentals, "data_raw/compustat_2020_2024.rds")
wrds_stop()
