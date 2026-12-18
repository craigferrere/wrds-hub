# Run from research-tools. Checks that wrds_help() matches what loads.
source("wrds-hub/R/startup.R")
wrds_load_tools()
known <- .wrds_function_list()
resolves <- vapply(strsplit(known$name, "::", fixed = TRUE), function(p) {
  if (length(p) == 2L) p[2L] %in% getNamespaceExports(p[1L]) else exists(p, envir = .GlobalEnv)
}, logical(1))
if (!all(resolves)) stop("Listed but missing: ", paste(known$name[!resolves], collapse = ", "))
loaded <- setdiff(ls(.GlobalEnv), "wrds")
loaded <- loaded[vapply(loaded, function(n) is.function(get(n, envir = .GlobalEnv)), logical(1))]
unlisted <- setdiff(loaded, c(known$name, "wrds_hub_path", "wrds_load_tools", "print.wrds_identifiers"))
if (length(unlisted)) stop("Loaded but not listed: ", paste(unlisted, collapse = ", "))
stopifnot(!anyDuplicated(known$name), setequal(known$category, names(.wrds_categories)))
for (topic in c(names(.wrds_categories), "all", "get_owners", "wrds::get_table", "zzz"))
  stopifnot(length(capture.output(wrds_help(topic))) > 0L)

# data.table must not replace dplyr's versions.
stopifnot(identical(first, dplyr::first), identical(between, dplyr::between))

# Company names
stopifnot(identical(
  normalize_company_name(c("Apple Inc.", "APPLE, INC", "KKR & Co. L.P.", "Foo Holdings, Inc.",
    "Ford Motor Co", "Costco Wholesale Corp /NEW/", "Macy's, Inc.", "AT&T Inc.", "Group", "", NA)),
  c("APPLE", "APPLE", "KKR", "FOO", "FORD MOTOR", "COSTCO WHOLESALE", "MACYS", "AT AND T", "GROUP", NA, NA)))

# Both date helpers agree; open-ended records count as valid.
x <- data.frame(id = 1, asof = as.Date("2020-06-01"),
  namedt = as.Date(c("2020-05-30", "2019-01-01")), nameenddt = as.Date(c("2020-05-31", NA)))
stopifnot(pick_best_by_date(x, "id")$namedt == as.Date("2019-01-01"),
          rank_matches_by_date(x, "id")$namedt[1L] == as.Date("2019-01-01"))
old <- x[1L, ]
stopifnot(nrow(pick_best_by_date(old, "id")) == 1L,
          nrow(pick_best_by_date(old, "id", require_overlap = TRUE)) == 0L)
x$overlap <- "a user's own column"
stopifnot(is.logical(rank_matches_by_date(x, "id")$date_overlap))
invisible(capture.output(print_all(data.frame(a = 1)), glimpse_all(tibble::tibble(a = 1))))
cat("PASS: help matches loaded functions, name cleanup, date matching, masking, printing.\n")
