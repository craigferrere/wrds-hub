# WRDS research hub

R tools for corporate law and governance research on WRDS: 13F ownership, owner
changes around events, SDC deals, CRSP prices, insiders, Schedule 13D/13G, ISS
meetings and fund votes. It is the toolkit behind the replication code for
*What the Merger Vote Proves*
([merger-vote-replication](https://github.com/craigferrere/merger-vote-replication)).

**You need your own WRDS account.** This repository contains code and notes
only. It holds no WRDS data, no metadata catalog and no vendor documents; the
catalog files are built on your machine by `wrds_catalog_refresh()`.

Setup: install the packages with `source("scripts/install.R")`, store your WRDS
login with `wrds::wrds_set_credentials(user_key = "wrds_username",
password_key = "wrds_password")` (see `guides/cran-wrds.md`), then
`source("R/startup.R")`. To load the hub at every RStudio start, run
`python3 scripts/configure-startup.py`.

## Using the hub

Local entry point for corporate law and governance research. Type **`wrds`**
(without angle brackets or parentheses) in a fresh interactive RStudio console.
This connects using your existing Keychain credentials, loads the research
packages/helpers, and prints the most-used functions and the category list. Repeated reads
reuse the connection. `wrds_stop()` closes it. `wrds_help()` repeats the screen,
`wrds_help("owners")` lists one category, and `wrds_help("all")` lists everything.
To add a function to the screen, add one line to `R/help.R`.

## Contents

- `R/`: startup shortcut and catalog/search helpers.
- `functions/`: general helpers (quarter dates, matching, event studies, 13F pulls) loaded with the tools.
- `guides/cran-wrds.md`: package assessment, all 13 public functions, defaults and credentials.
- `guides/company-identifiers.md`: `get_identifiers("Apple")`, linked IDs, dates, evidence and coverage.
  Use `get_links()` in the same guide for exact, dated links from known IDs.
- [Quarterly 13F holdings](guides/quarterly-owners.md): `get_owners()` for merger samples and other target lists.
- [Equity classes, votes and shares](guides/company-securities.md): `company_securities()` by GVKEY and fiscal period.
- [Indexes and owner types](guides/owner-types.md): `index_members()`, `in_index()`, `owner_breadth()`, `owner_horizon()`.
- [Notes from WRDS](guides/wrds-guidance/README.md): what WRDS says about grouping 13F owners into families.
- [Insiders](guides/insiders.md): `get_insiders()`, `insider_holdings()`, `fill_insider_gaps()`, Forms 3, 4 and 5.
- [Owners above 5%](guides/schedule-13d.md): `owners_13d()`, `get_13d()`, Schedule 13D and 13G.
- [One owner, every company](guides/owner-holdings.md): `owner_holdings()`, `find_owner()`, by SEC owner number.
- [Mergers and SEC filing lists](guides/deals.md): `get_deals()`, `find_filings()`.
- [Who sold, stayed or arrived](guides/owner-changes.md): `owner_changes()`, `portfolio_size()`, `split_factor()`, `cusip_history()`.
- [Owners of many stocks, risk and meetings](guides/owner-panel.md): `match_permno()`, `owner_panel()`, `filed_13f()`, `top_owner_turnover()`, `gini()`, `market_risk()`, `get_meetings()`.
- [Fund votes and holdings](guides/fund-votes.md): `get_fund_votes()`, `link_fund_portfolios()`, `fund_positions()`.
- [Prices](guides/prices.md): `get_prices()`, monthly or daily, newest CRSP data.
- [Projects](guides/projects.md): `join_project()`, `save_data()`, `load_data()`; when to use renv.
- `guides/research-directory.md`: research topics and starting tables.
- `catalog/`: live, account-specific `tables.csv`, `columns.csv`, `latest.rds`, built by `wrds_catalog_refresh()` (not in this repository).
- `catalog/research-tables.csv`, `catalog/research-columns.csv`: focused governance/research index.
- `catalog/snapshots/`: timestamped successful metadata snapshots.
- `catalog/research-starting-points.csv`: curated leads, separate from live verified metadata.
- `examples/research-workflow.R`: lazy queries and careful identifier linkage.
- `scripts/`: package installer and startup configuration installer.
- `config/research-schemas.txt`: schemas included in the focused research index.
- `tests/`: offline checks for startup, search and connection lifecycle.
- `wrds-hub.Rproj`: optional RStudio project with workspace restoration disabled.

## First session

```r
wrds
get_identifiers("Apple")        # ranked companies and linked identifiers
wrds_catalog_refresh()          # metadata only; refresh after subscription/schema changes
wrds_search("director")          # saved metadata; works offline after the first refresh
wrds_search("vote")
wrds_search("ownership")
wrds_columns("comp", "funda")
wrds_stop()
```

`wrds_catalog_refresh()` saves all table-level SELECT-accessible metadata by
default, including PostgreSQL column/table comments when supplied by WRDS.
No underlying observations or exact row counts are downloaded. A scoped refresh,
e.g. `wrds_catalog_refresh(schemas = c("comp", "crsp"))`, replaces the latest
catalog with that scope; previous successful snapshots remain in `snapshots/`.
Metadata visibility does not prove coverage, usability, or a successful data pull.
Empty comments are left empty. Verify vendor definitions and date coverage.

`wrds_search()` searches the smaller research index by default. Use
`wrds_search("keyword", scope = "all")` to search the full catalog. Edit
`config/research-schemas.txt` and run `wrds_research_index()` to change the
focused index without logging in or repeating the full metadata query.

Initial live verification on 2026-12-02: connection and `SELECT 1` succeeded;
the full catalog contained 93,239 tables and 2,205,990 columns. The focused
index contained 3,245 tables and 107,017 columns across 51 schemas. These
counts include tables/views and aliases, rather than unique vendor datasets.
Catalog timestamps are stored in UTC (the initial snapshot is dated December 3
UTC, corresponding to the evening of December 2 in New York).

Loaded on demand: `wrds`, `DBI`, `RPostgres`, `keyring`, `dplyr`, `dbplyr`,
`tidyr`, `readr`, `tibble`, `lubridate`, `purrr`, `glue`, `data.table`.
Loaded local helpers: `data_helpers.R`, `quarter_helpers.R`,
`date_matching_helpers.R`, `event_study_helpers.R`, `table_helpers.R`, and
`wrds_ownership_helpers.R` from `functions/`.

## RStudio and project startup

The installer appends an interactive-only block to `~/.Rprofile`, preserving
the previous contents. Opening this hub's `.Rproj` uses that home profile.
Normal startup registers the shortcut without loading packages or logging in.
Home startup does not run under `R --vanilla`/`Rscript --vanilla`.

R uses a project's `.Rprofile` instead of the home `.Rprofile` when one exists.
For such projects (including renv projects), add this **after renv activation**:

```r
source("/path/to/wrds-hub/R/startup.R")
```

Install packages into that project's library using `source(".../wrds-hub/scripts/install.R")`
and record the intentional additions in its lockfile. Project profiles and
lockfiles are not modified by this setup. If a restored workspace already
contains an object named `wrds`, the startup file preserves it; use
`con <- wrds_start()` or remove the old object and re-source startup.

For reproducible scripts, explicitly source startup and call `wrds_start()`;
record query dates, filters, variables, package versions and linkage rules.
Keep research extracts in each project's own data directories. The hub holds
metadata and guidance, and its generated catalog files are ignored by Git.

## Maintenance and undo

- Upgrade deliberately: `install.packages("wrds")`; review guide/API changes.
- Refresh catalog: `wrds_catalog_refresh()`; inspect its timestamp and scope.
- Move the hub: rerun `python3 scripts/configure-startup.py` from its new location.
- Undo startup: remove only the `BEGIN research-tools WRDS hub` through
  `END research-tools WRDS hub` block in `~/.Rprofile`, or restore its saved backup
  if there have been no subsequent profile changes.
- Run offline checks from the folder that contains the hub: `Rscript --vanilla wrds-hub/tests/test-hub.R`.

## License

MIT. See `LICENSE`. WRDS data and documentation remain subject to your WRDS and vendor agreements.
