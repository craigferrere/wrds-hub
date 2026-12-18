# The opening screen and the function list. To add a function, add one line to
# .wrds_function_list(); tests/test-help.R fails if a listed function is missing
# or a loaded function is not listed.

.wrds_categories <- c(
  connect = "Connect and disconnect",
  project = "Join projects, save and load data",
  find    = "Find which table or column holds the data",
  ids     = "Look up and link company identifiers",
  owners  = "Institutional owners (13F holdings)",
  ownership_composition = "Owner entry, exit, and overlap",
  insiders = "Insiders (Forms 3, 4, 5) and owners above 5% (13D, 13G)",
  deals   = "Mergers and SEC filing lists",
  votes   = "How mutual funds voted and what they held",
  shares  = "Share classes, votes, share counts, index membership",
  prices  = "Stock prices and security names (CRSP)",
  company = "Financial statements and other tables",
  dates   = "Quarters and date matching",
  events  = "Event-study panels around deals",
  clean   = "Clean names, CUSIPs and other IDs",
  check   = "Check data before you trust it",
  view    = "Print wide results in full"
)

.wrds_function_list <- function() {
  row <- function(category, name, does, example) {
    data.frame(category = category, name = name, does = does, example = example)
  }
  do.call(rbind, list(
    row("connect", "wrds_start", "Connect, or reuse the open connection", "con <- wrds_start()"),
    row("connect", "wrds_stop", "Disconnect", "wrds_stop()"),
    row("connect", "wrds_help", "Show this screen, a category or a function", "wrds_help(\"owners\")"),

    row("project", "projects", "List your projects", "projects"),
    row("project", "join_project", "Work in a project; part of the name is enough", "join_project(\"corwin\")"),
    row("project", "save_data", "Save a dated copy and a note", "save_data(owners, \"ford_owners\")"),
    row("project", "load_data", "Load the newest copy; empty () lists them", "owners <- load_data(\"ford_owners\")"),
    row("project", "new_project", "Make a project with standard folders", "new_project(\"board-votes\")"),
    row("project", "leave_project", "Leave the project", "leave_project()"),

    row("find", "wrds_search", "Search saved table and column names", "wrds_search(\"director\")"),
    row("find", "wrds_columns", "List the columns of one table", "wrds_columns(\"comp\", \"funda\")"),
    row("find", "wrds_catalog_refresh", "Update the saved list of tables", "wrds_catalog_refresh()"),
    row("find", "wrds_research_index", "Rebuild the shorter research list", "wrds_research_index()"),
    row("find", "wrds_catalog", "Load the full saved list", "wrds_catalog()"),
    row("find", "wrds::list_subscriptions", "Databases you can open", "wrds::list_subscriptions(wrds)"),
    row("find", "wrds::list_tables", "Tables in one database", "wrds::list_tables(wrds, \"comp\")"),

    row("ids", "pick_company", "Find a company and choose it from a list", "ford <- pick_company(\"Ford\")"),
    row("ids", "get_identifiers", "Search by company name or ticker", "get_identifiers(\"Apple\")"),
    row("ids", "get_links", "Link known IDs on a date", "get_links(\"037833\", \"2024-12-31\", id_type = \"cusip6\")"),
    row("ids", "wrds_link_ccm_history", "GVKEY-PERMNO link records", "wrds_link_ccm_history(wrds, gvkey = \"001690\")"),
    row("ids", "wrds_link_ibes_history", "IBES-PERMNO link records", "wrds_link_ibes_history(wrds, permno = 14593)"),
    row("ids", "wrds::link_ccm", "CRAN version of the GVKEY-PERMNO links", "wrds::link_ccm(wrds)"),
    row("ids", "wrds::link_ibes_crsp", "CRAN version of the IBES links", "wrds::link_ibes_crsp(wrds)"),

    row("owners", "get_owners", "Who held these stocks in a quarter", "get_owners(\"2024-12-31\", cusip6, c(\"037833\", \"594918\"))"),
    row("owners", "get_manager_families", "Map S34 managers using dated family evidence", "get_manager_families(c(9385, 90457), \"2024-12-31\", brand_proxy = TRUE)"),
    row("owners", "add_manager_families", "Attach family IDs to an existing holdings pull", "add_manager_families(owners, crosswalk = \"manager-families.csv\")"),
    row("owners", "owner_breadth", "Companies each owner family held, by index", "owner_breadth(\"2024-12-31\")"),
    row("owners", "owner_horizon", "Short-, medium- or long-term owners", "owner_horizon(\"2024-12-31\")"),
    row("owners", "portfolio_size", "Positions in each manager's whole portfolio", "portfolio_size(data.frame(mgrno = 90457, rdate = \"2015-12-31\"))"),
    row("owners", "missing_owners", "Large owners with no data in a quarter", "missing_owners(\"2026-03-31\")"),
    row("owners", "pull_tfn_manager_vintages", "Each manager's first report per quarter", "pull_tfn_manager_vintages(wrds, \"2024-01-01\", \"2024-12-31\")"),
    row("owners", "pull_tfn_first_vintage_holdings", "Large holdings pull, can save to disk", "pull_tfn_first_vintage_holdings(wrds, dates, cusips)"),
    row("owners", "process_13f_holdings_chunk", "Link, split-adjust and total a raw holdings chunk", "process_13f_holdings_chunk(holdings, managers, names, crsp_quarterly)"),
    row("owners", "map_holdings_to_permno", "Add PERMNOs to holdings", "map_holdings_to_permno(holdings, names)"),
    row("owners", "adjust_13f_shares", "Adjust holdings for stock splits", "adjust_13f_shares(holdings, crsp_quarterly)"),
    row("owners", "aggregate_13f_holdings", "One row per manager, stock and quarter", "aggregate_13f_holdings(holdings)"),
    row("owners", "combine_13f_aggregates", "Combine results from several pulls", "combine_13f_aggregates(chunks)"),
    row("owners", "build_io_firm_quarter_panel", "Institutional share of each firm by quarter", "build_io_firm_quarter_panel(holdings, crsp_quarterly)"),

    row("ownership_composition", "compare_owner_snapshots", "Compare owner entry, exit, share changes, and overlap", "compare_owner_snapshots(before, after)"),

    row("ownership_composition", "owner_changes", "Who sold, stayed or arrived between two quarters", "owner_changes(13134, \"2015-12-31\", \"2016-03-31\")"),
    row("owners", "owner_panel", "Owners of many stocks in many quarters", "owner_panel(c(13134, 13134), c(\"2015-12-31\", \"2016-03-31\"))"),
    row("owners", "filed_13f", "Did a manager file a 13F that quarter?", "filed_13f(11371, \"2021-03-31\")"),
    row("ownership_composition", "top_owner_turnover", "How much the largest owners changed", "top_owner_turnover(changes, k = 10)"),
    row("ownership_composition", "gini", "How unequal a set of amounts is, 0 to 1", "gini(c(1, 1, 8))"),
    row("ids", "match_permno", "One stock for each CUSIP and date", "match_permno(\"779287\", \"2016-05-24\")"),
    row("deals", "get_meetings", "Record dates, meeting dates and vote counts", "get_meetings(\"779287\", \"2016-01-01\", \"2016-12-31\")"),
    row("prices", "market_risk", "Beta and other risk over dated windows", "market_risk(13134, \"2016-01-01\", \"2016-04-30\")"),
    row("insiders", "get_insiders", "Every Form 3, 4 and 5 in a period", "get_insiders(\"AAPL\", \"2024-12-31\", look_back = 5)"),
    row("insiders", "insider_holdings", "What insiders held on a date, each block once", "insider_holdings(\"AAPL\", \"2024-12-31\")"),
    row("insiders", "fill_insider_gaps", "Add shares that only the proxy statement shows", "fill_insider_gaps(holdings)"),
    row("insiders", "owner_holdings", "One owner's stakes in every company", "owner_holdings(\"Carl Icahn\", \"2024-12-31\")"),
    row("insiders", "find_owner", "Find an owner's SEC number by name", "find_owner(\"Carl Icahn\")"),
    row("insiders", "owners_13d", "Owners above 5% on a date, from Schedule 13D", "owners_13d(\"SGEN\", \"2020-12-31\")"),
    row("insiders", "get_13d", "Every Schedule 13D or 13G in a period", "get_13d(\"SGEN\", \"2020-12-31\", forms = c(\"13D\", \"13G\"))"),

    row("ids", "cusip_history", "Every CUSIP a stock has used", "cusip_history(13134)"),
    row("shares", "split_factor", "CRSP split factor on a date", "split_factor(13134, \"2016-05-24\")"),
    row("deals", "get_deals", "Search mergers by buyer stake, type and date", "get_deals(\"2016-01-01\", \"2016-12-31\", stake = c(25, 100), public = TRUE)"),
    row("deals", "find_filings", "List SEC filings of one type, by state", "find_filings(\"SC 13E3\", \"2016-01-01\", \"2016-12-31\", state = \"DE\")"),
    row("votes", "get_fund_votes", "Each fund's vote at a meeting", "get_fund_votes(\"779287\", \"2016-06-23\")"),
    row("votes", "link_fund_portfolios", "Add each fund's CRSP portfolio number", "link_fund_portfolios(votes)"),
    row("votes", "fund_positions", "Shares of a stock in each portfolio", "fund_positions(1025579, 13134, \"2016-03-31\")"),
    row("shares", "index_members", "Every stock in an index on a date", "index_members(\"sp500\", \"2024-12-31\")"),
    row("shares", "in_index", "Was each stock in an index?", "in_index(c(\"AAPL\", \"F\"), \"2024-12-31\")"),
    row("shares", "company_securities", "Share classes, votes and share counts", "company_securities(\"160329\", \"2024-01-01\", \"2024-12-31\")"),

    row("prices", "get_prices", "Monthly or daily prices, newest data", "get_prices(\"AAPL\", \"2024-01-01\", \"2026-06-30\")"),
    row("prices", "pull_crsp_monthly_stock", "Monthly prices for the 13F steps", "pull_crsp_monthly_stock(wrds, 14593, \"2020-01-01\", \"2024-12-31\")"),
    row("prices", "pull_crsp_name_history", "Names and CUSIPs for the 13F steps", "pull_crsp_name_history(wrds, 14593, \"2020-01-01\", \"2024-12-31\")"),
    row("prices", "build_crsp_monthly_security_panel", "Add names and share codes to prices", "build_crsp_monthly_security_panel(prices, names)"),
    row("prices", "prepare_crsp_quarterly", "Quarter-end price, shares, market value", "prepare_crsp_quarterly(monthly)"),

    row("company", "wrds::get_compustat", "Financial statements", "wrds::get_compustat(wrds, lazy = TRUE)"),
    row("company", "wrds::get_company", "Current company details", "wrds::get_company(wrds, lazy = TRUE)"),
    row("company", "wrds::get_table", "Any table; filter before collect()", "wrds::get_table(wrds, \"comp\", \"funda\")"),

    row("dates", "qend", "Last day of the quarter", "qend(\"2024-05-15\")"),
    row("dates", "qend_prev", "Last day of the quarter before", "qend_prev(\"2024-05-15\")"),
    row("dates", "qseq", "Every quarter-end in a range", "qseq(\"2024-01-01\", \"2024-12-31\")"),
    row("dates", "q_index", "Number quarters in order", "q_index(\"2024-06-30\")"),
    row("dates", "q_offset", "Move forward or back by quarters", "q_offset(\"2024-06-30\", -4)"),
    row("dates", "last_observable_quarter", "Latest quarter-end by a date", "last_observable_quarter(\"2024-06-15\")"),
    row("dates", "pick_best_by_date", "Keep the record valid on a date", "pick_best_by_date(df, \"id\", require_overlap = TRUE)"),
    row("dates", "rank_matches_by_date", "Rank every candidate record by date", "rank_matches_by_date(df, \"id\")"),

    row("events", "build_deal_event_panel", "Firm-quarter panel around each deal", "build_deal_event_panel(deals, panel, \"target_permno\", \"target\")"),
    row("events", "select_event_deals", "Deals with data before the event", "select_event_deals(deals, panel)"),
    row("events", "add_quarter_event_time", "Quarters before or after the event", "add_quarter_event_time(df, \"rdate\", \"t_0\")"),
    row("events", "assign_event_buckets", "Group event quarters", "assign_event_buckets(-4:4)"),
    row("events", "filter_event_window", "Keep quarters near the event", "filter_event_window(df)"),

    row("clean", "normalize_company_name", "Company name without Inc., Corp., etc.", "normalize_company_name(\"Apple Inc.\")"),
    row("clean", "clean_cusip", "CUSIP at a set length, or NA", "clean_cusip(x, 8)"),
    row("clean", "normalize_cusip8", "First eight CUSIP characters", "normalize_cusip8(\"037833100\")"),
    row("clean", "clean_id_column", "Tidy an ID column", "clean_id_column(df, \"cusip\")"),
    row("clean", "first_integer_id", "First number in \"12;34\"", "first_integer_id(\"12;34\")"),
    row("clean", "split_integer_ids", "Every number in \"12;34\"", "split_integer_ids(\"12;34\")"),
    row("clean", "normalize_text", "Trim extra spaces", "normalize_text(x)"),
    row("clean", "normalize_upper", "Trim extra spaces, then capitals", "normalize_upper(x)"),
    row("clean", "empty_to_na", "Turn blanks into NA", "empty_to_na(x)"),
    row("clean", "percent", "0.25 to \"25%\"", "percent(0.25)"),
    row("clean", "keep_first_vintage", "Keep the earliest version of a report", "keep_first_vintage(df, \"mgrno\", \"rdate\", \"fdate\")"),
    row("clean", "mark_reporting_spells", "Flag gaps in reporting", "mark_reporting_spells(df, \"mgrno\", \"rdate\")"),

    row("check", "assert_unique", "Stop if IDs repeat", "assert_unique(df, c(\"permno\", \"date\"))"),
    row("check", "find_duplicates", "Show repeated rows", "find_duplicates(df, \"permno\")"),
    row("check", "join_rate", "How many rows found a match", "join_rate(left, right, \"permno\")"),
    row("check", "quick_summary", "Rows, duplicates, missing values", "quick_summary(df)"),
    row("check", "na_count", "Missing values per column", "na_count(df)"),
    row("check", "pct_missing", "Missing share per column", "pct_missing(df)"),
    row("check", "count_unique", "Distinct values in a column", "count_unique(df, \"permno\")"),
    row("check", "value_summary", "Mean, median, min and max", "value_summary(df$ret)"),

    row("view", "print_all", "Print every row and column", "print_all(result)"),
    row("view", "glimpse_all", "One line per column", "glimpse_all(result)"),
    row("view", "print_objects", "Print several results", "print_objects(a, b)")
  ))
}

# wrds_help()             opening screen
# wrds_help("owners")     one category
# wrds_help("all")        every function
# wrds_help("get_owners") one function and its options
wrds_help <- function(topic = NULL) {
  known <- .wrds_function_list()
  show <- function(category) {
    rows <- known[known$category == category, ]
    cat("\n", category, ": ", .wrds_categories[[category]], "\n", sep = "")
    cat(sprintf("  %-34s %s\n      %s\n", rows$name, rows$does, rows$example), sep = "")
  }
  if (is.null(topic)) {
    cat("\nWRDS hub | ", wrds_hub_path(), "\n\nMost used\n", sep = "")
    start <- c("join_project", "pick_company", "get_identifiers", "get_links", "get_owners", "get_prices", "company_securities", "save_data", "wrds_search")
    rows <- known[match(start, known$name), ]
    cat(sprintf("  %-58s %s\n", rows$example, rows$does), sep = "")
    cat("\nList functions by category\n")
    cat(sprintf("  %-22s %s (%d)\n", sprintf("wrds_help(\"%s\")", names(.wrds_categories)),
                .wrds_categories, as.integer(table(factor(known$category, names(.wrds_categories))))), sep = "")
    cat("\n  wrds_help(\"all\")        Every function\n",
        "  wrds_help(\"get_owners\") One function and its options\n",
        "  wrds_help()             This screen\n",
        "  wrds_catalog_refresh()  Update the saved list of tables\n",
        "  wrds_stop()             Disconnect; type wrds to reconnect\n\n", sep = "")
    return(invisible(known))
  }
  if (!is.character(topic) || length(topic) != 1L || is.na(topic)) {
    stop("Use one topic in quotes, such as wrds_help(\"owners\").", call. = FALSE)
  }
  topic <- trimws(topic)
  if (tolower(topic) == "all") {
    for (category in names(.wrds_categories)) show(category)
  } else if (tolower(topic) %in% names(.wrds_categories)) {
    show(tolower(topic))
  } else if (any(hit <- known$name == topic | sub("^wrds::", "", known$name) == topic)) {
    rows <- known[hit, ]
    cat("\n", rows$name[1L], ": ", rows$does[1L], "\n  Example: ", rows$example[1L], "\n", sep = "")
    parts <- strsplit(rows$name[1L], "::", fixed = TRUE)[[1L]]
    fun <- tryCatch(if (length(parts) == 2L) getExportedValue(parts[1L], parts[2L]) else
      get(parts[1L], envir = .GlobalEnv, mode = "function"), error = function(e) NULL)
    if (is.null(fun)) {
      cat("  Type wrds to load it and see its options.\n")
    } else {
      options <- formals(fun)
      cat("  Options:\n")
      for (option in names(options)) {
        default <- paste(deparse(options[[option]]), collapse = " ")
        cat("    ", option, if (nzchar(default)) paste0(" = ", default), "\n", sep = "")
      }
    }
  } else {
    near <- known$name[grepl(tolower(topic), tolower(paste(known$name, known$does)), fixed = TRUE)]
    cat("\nNothing is called \"", topic, "\".\n", sep = "")
    if (length(near)) cat("Closest: ", paste(near, collapse = ", "), "\n", sep = "")
    cat("Categories: ", paste(names(.wrds_categories), collapse = ", "), "\n", sep = "")
  }
  cat("\n")
  invisible(known)
}
