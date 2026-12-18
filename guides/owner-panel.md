# Owners of many stocks over many quarters

```r
match_permno("779287", "2016-05-24", ticker = "RSE")      # CUSIP to stock ID (PERMNO)
panel <- owner_panel(c(13134, 13134), c("2015-12-31", "2016-03-31"))
attr(panel, "stocks")                                     # share owned by institutions
moves <- owner_changes(13134, "2015-12-31", "2016-03-31", panel = panel)
top_owner_turnover(moves, k = c(5, 10, 20))
gini(c(1, 1, 8))
```

Pull the panel once and save it. `owner_changes(panel = panel)` then works without pulling again.

| Function | Gives |
|---|---|
| `match_permno()` | One stock for each CUSIP and date. `us_common` is `FALSE` for REITs and foreign companies |
| `owner_panel()` | One row per owner, stock and quarter |
| `top_owner_turnover()` | How much the largest owners changed. 0 is no change, 1 is all new |
| `filed_13f()` | Whether a manager reported at all that quarter |
| `gini()` | How unequal amounts are. 0 is equal, near 1 is one big holder |

- Owners come from each manager's first report for the quarter. Shares are adjusted for splits.
- `owned` can pass 1. Two managers sometimes report the same shares.
- `matched_by` says `(other date)` when the CUSIP was not in use that day. Check those.
- Some managers skip a quarter. They look like they sold. Check with `filed_13f()`.
- `attr(panel, "stocks")` has two warnings. `listed` is `FALSE` after the stock stopped trading.
  `thin` is `TRUE` when far fewer owners than usual appear, which often means LSEG is missing data.
- LSEG sometimes files a stock under a later company's CUSIP. Example: 21st Century Fox in 2018 is under `35137L10`.
  Give those in `other_cusips`.

# Risk over dated windows

```r
market_risk(13134, "2016-01-01", "2016-04-30", partner = 14593)
```

Daily returns against the market. `idio_vol` is the part the market does not explain.
`partner` is a second stock, such as the buyer in a merger.

# Shareholder meetings

```r
get_meetings("779287", "2016-01-01", "2016-12-31", about = "merger")
```

One row per ballot item, from ISS: record date, meeting date and vote counts. ISS starts in 2003.
