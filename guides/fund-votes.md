# How funds voted, and what they held

```r
v <- get_fund_votes("779287", "2016-06-23")      # ballots from ISS (Form N-PX)
v <- link_fund_portfolios(v)                      # adds the CRSP portfolio number
fund_positions(v$crsp_portno, 13134, "2016-03-31")
```

| Step | What it does |
|---|---|
| `get_fund_votes()` | One row per fund ballot. `item = "M0405"` is the merger vote; `item = NULL` gives all |
| `link_fund_portfolios()` | Matches each fund by SEC series number, else by same trust and same name |
| `fund_positions()` | Shares held: `0` = reported but not held; `NA` = no report that day |

**Check by hand:**
- ISS's CUSIP can be missing or belong to another class. Compare with `cusip_history()`.
- `shares_voted` is often blank.
- Vanguard has gaps in ISS. Its own N-PX filings are more complete.
- A fund with two possible portfolios gets no link. Some names are spelled differently and need review.
