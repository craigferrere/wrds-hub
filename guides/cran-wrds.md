# CRAN wrds in this workflow

Reviewed 2026-12-02 against CRAN wrds 0.1.1 and the installed namespace/source.
This package provides a useful DBI/dbplyr interface. Use its public functions
instead of maintaining another generic SQL downloader. The local hub adds
startup, your existing ownership helpers, and a persistent metadata catalog.
The package does not supply a corporate-governance data dictionary or ready-made
ISS, BoardEx, voting, activism, or institutional-ownership research panels.

## Public function reference

| Function | Use in this workflow |
|---|---|
| `wrds_connect(user_key, password_key)` | DBI Postgres connection using macOS Keychain credentials. Hub passes your existing `wrds_username` / `wrds_password` service names. Package defaults are `wrds_user` / `wrds_pw`. |
| `wrds_disconnect(con)` | Disconnect a connection. Use `wrds_stop()` for the hub's managed connection. |
| `wrds_set_credentials(user_key, password_key)` | Interactive credential setup. Specify hub keys as shown below. |
| `wrds_update_password(password_key)` | Interactive password update; specify `password_key = "wrds_password"`. |
| `list_subscriptions(con)` | Discover accessible schemas. Availability depends on the account. |
| `list_tables(con, library)` | Discover tables in one schema. |
| `describe_table(con, library, table, n = 20, max_cols = 25)` | Column types, row count and sample values; even `n = 0` still counts rows. Use local `wrds_columns()` for routine metadata browsing. |
| `get_table(con, library, table, columns = NULL, n = Inf, lazy = TRUE)` | Generic access; lazy by default. Filter/select before `collect()`. |
| `get_compustat(con, ..., lazy = FALSE)` | Annual/quarterly NA/global fundamentals; collected by default. Prefer `lazy = TRUE`, explicit dates and columns. |
| `get_company(con, region = "na", columns = NULL, n = Inf, lazy = FALSE)` | Company header data; collected by default. Header attributes are current and require care in historical studies. |
| `link_ccm(con, linktype = c("LC", "LU", "LS"), linkprim = c("P", "C"), ..., lazy = FALSE)` | Convenience GVKEY–PERMNO links. Includes secondary-security links by default. Replaces missing end dates with the maximum observed end date. Prefer raw `crsp.ccmxpf_lnkhist` when preserving open-ended links matters. |
| `link_ibes_crsp(con, max_score = 5L, ..., lazy = FALSE)` | IBES–CRSP links from `wrdsapps_link_crsp_ibes.ibcrsphist`. Apply date windows and choose match-quality tolerance explicitly. |
| `sic_2digit(sic)` | Takes the first two characters; pad short numeric SICs to four digits first if leading zeroes matter. |

Use `wrds::` prefixes in saved research scripts, especially for connection
functions, because existing `functions/wrds.R` defines functions with the same
names. Internal functions listed in the manual (such as `compustat_config` and
`smart_collect`) are not public APIs and should not become workflow dependencies.

## Research defaults to review

Compustat defaults to industrial (`INDL`), consolidated (`C`) statements;
NA additionally uses `datafmt = "STD"`, `popsrc = "D"`. Global uses
`HIST_STD` and `I`. These filters define the sample and need to appear in methods
notes. Use `indfmt = "FS"` when the financial-services format is intended.
`columns` replaces default variables; `add_columns` supplements them.
`fill_sic = TRUE` uses historical SIC where present and fills with header SIC,
but the fill join is not applied in lazy mode. Avoid silently treating filled
header values as historically observed classifications.

In company header data, `state` is not a substitute for an explicitly verified
state-of-incorporation variable. Discover and verify the appropriate field and
its history before researching Delaware incorporation or jurisdiction changes.

## Credentials

The hub reuses your existing Keychain service names; credentials are never saved
in the hub's files. If they are missing, run this yourself in RStudio:

```r
wrds::wrds_set_credentials(
  user_key = "wrds_username", password_key = "wrds_password"
)
# After a password change:
wrds::wrds_update_password(password_key = "wrds_password")
```

WRDS may require Duo enrollment/approval and acceptance of its terms. Complete
any account prompts yourself. If you already use package-default credentials,
set `options(wrds.credential_keys = c("wrds_user", "wrds_pw"))` before connecting.

## Sources

- [CRAN package page](https://cran.r-project.org/package=wrds)
- [CRAN reference manual](https://cran.r-project.org/web/packages/wrds/refman/wrds.html)
- [Package README](https://cran.r-project.org/web/packages/wrds/readme/README.html)
- Installed package functions and exports, inspected using R 4.5.1.
