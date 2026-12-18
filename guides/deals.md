# Mergers and SEC filing lists

```r
get_deals("2014-03-14", "2024-12-31", stake = c(25, 100), sought = 100, tender = FALSE, public = TRUE)
get_deals("2014-01-01", "2024-12-31", ids = "779287")      # by target CUSIP
find_filings("SC 13E3", "2014-03-14", "2025-12-31", state = "DE")
```

## get_deals: one row per deal, from LSEG (SDC)

| Option | Keeps |
|---|---|
| `stake = c(25, 100)` | Buyer already held 25% or more, and less than 100% |
| `sought = 100` | Buyer wants to end with 100% |
| `form` | Deal types, such as `c("Merger", "Acq. Rem. Int.")` |
| `tender` | `TRUE` tender offers, `FALSE` all others |
| `public` | `TRUE` public targets, `FALSE` all others |
| `buyer_public` | The same for buyers |
| `status` | Such as `"Completed"` |
| `nation = "US"` | Both sides in that country |
| `owned = 100` | Buyer owned this percent after the deal |
| `different_parents = TRUE` | Drops deals inside one company group |

`pct_cash` and `pct_stock` say how the buyer paid.

`in_compustat`, `gvkey` and `incorporated` come from Compustat.

**Check by hand:**
- The state is Compustat's **current** one. Companies move.
- LSEG leaves many stakes blank. `stake` drops those deals.
- LSEG calls some public targets "subsidiaries", and some U.S. ones foreign.

In the MOM project, these two problems hid all nine deals that `find_filings("SC 13E3")` later found.

## find_filings: SEC filings and the company they are about

`state` uses the state in SEC records. One filing can name several companies.
