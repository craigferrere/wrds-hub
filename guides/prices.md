# Get stock prices

```r
get_prices("AAPL", "2024-01-01", "2026-06-30")                    # monthly
get_prices("AAPL", "2026-06-01", "2026-06-30", daily = TRUE)      # daily
ford <- pick_company("Ford")
get_prices(ford, "2020-01-01")                                    # through the newest date
get_prices("004839", "2020-01-01", id_type = "gvkey")
get_prices(c("AAPL", "MSFT"), c("2024-01-01", "2020-01-01"), c("2024-06-30", "2020-06-30"))
```

## IDs

Use a table from `pick_company()`, or PERMNOs, GVKEYs, tickers or CUSIPs (6, 8
or 9 characters). Write CUSIPs and GVKEYs in quotes to keep leading zeros.

- A number of up to five digits is read as a PERMNO.
- A six-digit number could be a GVKEY or a CUSIP, so add `id_type`.
- A ticker means the last stock to use it in your dates. It returns that stock's
  whole history in those dates: `"META"` includes the years it traded as FB.
- A GVKEY, six-digit CUSIP or plain ticker can return several share classes.
  Use `"BRK.B"` for one class.
- `pick_company()` supplies the main listing only. Use the GVKEY for every class.

## Columns

| Column | Meaning |
|---|---|
| `price`, `price_type` | Closing price, and whether it was a trade or a bid-ask average |
| `return`, `return_no_dividends` | Return for the month or day. 0.05 means 5% |
| `shares_outstanding`, `market_cap` | Actual shares and dollars (CRSP stores thousands) |
| `adj_price`, `adj_shares` | Adjusted for splits |
| `us_common` | Ordinary share of a U.S. company. `common_only = TRUE` keeps only these |
| `delisted` | Last month or day, when the stock left the exchange |
| `return_note` | Why a return is unusual. Blank for most rows |

`attr(result, "coverage")` shows what was found for each ID.

## Differences from the old CRSP files

- Old files stop at the end of 2024. These use CRSP's quarterly files, which
  reached September 30, 2026 when checked on December 2, 2026.
- Monthly returns include the delisting return when CRSP has one. Old `ret` left it out.
- A new stock's first return covers part of a month. The old files left it blank.
- Monthly returns are built from daily returns. From 2015 to 2024, 97.6% match the
  old files; most others differ by less than half a percentage point.
- Newest data can be revised. Save a copy with `save_data()` for a paper.

## The 13F ownership steps

`pull_crsp_monthly_stock()` and `pull_crsp_name_history()` now use the new files too.
Column names are unchanged. To rerun an older project with the old files, put this
line at the top of its script:

```r
options(wrds.crsp = "old")
```

What can change in a project that does not add it:

- `ret` includes the delisting return.
- Market value (`ME`) is the actual price times actual shares. The earlier formula used
  split-adjusted figures and was off in about 2% of rows.
- CRSP later corrected some share counts, mostly for December 2024.
- Share codes are rebuilt from CRSP's new fields. They matched 99.9% of the time from
  2015 to 2024.

Do not combine saved split-adjusted figures from one set of files with the other.

## Known gap: 13F data for March 31, 2026

In the data behind `get_owners()`, Vanguard Group has no holdings this quarter. Its shares
moved to two new filers, Vanguard Capital Management and Vanguard Portfolio Management,
which that data does not include. FactSet has both, so `owner_breadth()` counts them.
Norges Bank's main report is missing from both sources this quarter.
The [13F guide](quarterly-owners.md) explains the warning that flags such gaps.
