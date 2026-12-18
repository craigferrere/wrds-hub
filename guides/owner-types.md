# Index membership and owner types

## Was a stock in an index?

```r
index_members("sp500", "2024-12-31")                    # every member
in_index(c("AAPL", "F"), "2024-12-31")                  # TRUE or FALSE
in_index(merger_targets, announce_dates, "russell2000", id_type = "gvkey")
```

| Index | Years | Source |
|---|---|---|
| `sp500` | 1925 to September 2026 | CRSP |
| `russell1000`, `russell2000`, `russell3000`, `russell2500`, `russell_midcap`, `russell_top200` | December 1978 to October 2026, month-end lists | FTSE Russell |
| `nasdaq100`, `dow30` | 1995 (Nasdaq), long history (Dow), to today | Compustat |
| `sp100`, `sp400`, `sp600`, `sp1500` | 1990 to January 2, 2002, and today only | Compustat |

For the S&P 100, 400, 600 and 1500, I found no full history after January 2, 2002 in the WRDS
tables checked on December 2, 2026. Other years stop with a message, because using today's members would leave out companies that dropped out.

## How many companies does each owner family hold?

```r
b <- owner_breadth("2024-12-31")
owner_breadth("2024-12-31", index = c("sp500", "nasdaq100"))
```

One row per family, such as all of BlackRock. `companies` counts every company in CRSP, once
each, even if the family owns two share classes. `sp500` counts companies in the index, and
`sp500_percent` is the share of the index held. `attr(b, "families")` lists each owner and
how its family was found.

- Holdings come from FactSet. Families use FactSet's top parent company.
- **Parents are today's parents.** An owner bought in 2020 counts with its buyer in 2005 too.
- Owners without a listed parent count alone: about 2% of reported value in 2025.
- **A government is not a family.** CalPERS and CalSTRS count separately, not as "State of California."
  These owners use FactSet's smaller grouping, marked `split from government`.
- Companies owned by a government fund may count apart from it. For example, SeaTown, owned by Temasek, counts alone.
- [What WRDS says about families](wrds-guidance/owner-families.md), and how this compares.
- A quarter still being reported stops with a message.
- The first run for a quarter takes about one to two minutes.

## Short-, medium- or long-term owner

```r
h <- owner_horizon("2024-12-31")                 # every manager; a few minutes
h <- owner_horizon("2024-12-31", c(9385, 90457)) # a few managers; seconds
owners <- dplyr::left_join(owners, h[c("manager_number", "horizon")], by = "manager_number")
```

Based on Cox, Mondino and Thomas, 69 Duke L.J. 503, 559-64 (2019):

1. Each quarter, take the smaller of what the owner bought and what it sold.
2. Divide by the average size of its portfolio that quarter.
3. Compound four quarters into a yearly rate, `turnover`.
4. Above 1 is `short`, 0.33 to 1 is `medium`, below 0.33 is `long`.

Step 1 uses the average of the two quarter-end prices. That detail comes from Agarwal, Fos
and Jiang (2013), the study the article relies on (working paper, page 10, note 20).

- `horizon` is blank unless the owner reported in all five quarter-ends.
- **One choice is mine:** the article does not say which four quarters to use. This uses the
  four ending on your date.
- A stock bought out for cash counts as a sale.
- Trades made and reversed within a quarter are not visible.
- It classifies managers (the 13F filer), as the article does, not families.
- The measure counts all trading, including index changes. It does not single out
  merger arbitrage.
