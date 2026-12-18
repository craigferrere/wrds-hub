# Equity classes, votes, and shares outstanding

```r
# Latest observed fiscal period on or before the date, per company
company_securities("160329", "2024-12-31")

# All fiscal periods ending in an inclusive range, for one or more GVKEYs
classes <- company_securities(c("160329", "001690"), "2024-01-01", "2024-12-31")

# Restrict the available share filings to those dated by a research cutoff
company_securities("160329", "2024-12-31", filed_by = "2024-12-31")
```

The lookup uses Capital IQ Capital Structure equity observations. The issue ID
identifies the class, including classes that do not trade publicly. A security
ID is included when Capital IQ supplies one. Keep issue identifiers as strings.
Use `attr(classes, "coverage")` to see which GVKEYs returned observations.

- `equity_class` and `equity_type` give the class description and vendor category.
  `issue_start` and `issue_inactive` give the class dates where available.
- `votes_per_share` uses Capital IQ's numeric value for actual voting rights.
  Explicitly nonvoting shares receive zero. Complex terms, unknown votes, and
  missing values stay `NA`. `voting_status` identifies the vendor's classification.
- `shares_outstanding` is each class's share count at the period's end, as it was then.

## How share counts are corrected

Capital IQ shows old counts in **today's** split terms. Apple had 4.4 billion shares at the end of 2019;
Capital IQ shows 17.5 billion, because Apple split 4-for-1 in 2020. The function puts old counts back.

1. **Splits.** It tries Compustat's split factor, then CRSP's, then no change. It uses the first one that
   makes the classes add up to Compustat's company total (within 3%). If none does, it uses the closest.
   Classes that split separately, such as Berkshire's, each get their own factor.
2. **Repeats.** Some classes are listed twice, usually once exact and once rounded. It keeps the exact one.
   If the two differ by more than 1%, it keeps the one that fits the company total and warns you.
3. **Blanks.** If there is no period-end count, it uses the count on the filing date, a few weeks later.

| Column | What it shows |
|---|---|
| `shares_outstanding` | The corrected count |
| `shares_listed` | Capital IQ's own number |
| `split_factor` | What it was divided by. 1 means no change. |
| `count_basis` | `"period end"`, or `"filing date"` for a filled blank |
| `company_total` | Compustat's count for the whole company |
| `total_check` | `"matches"` (within 5%), `"differs"` or `"not checked"` |
| `repeats_differ` | The class was listed twice with different counts |

About 5% of companies do not match Compustat. You get a warning; look at `total_check` before using those.

As a separate check, one-class companies with later splits were compared with CRSP. Counts within 5% of
CRSP's rose from 2-3% to 86-87% (four dates, 2006-2024). For companies without splits it is 90-92%.

Two limits: `company_total` is only a check, so it may come from a report filed after `filed_by`. And a count
rounded to zero after a huge reverse split is left blank.

## Dates

`period_end` dates the share count. `filing_date` dates its source disclosure.
The optional filing cutoff limits which reports can supply a count. Capital IQ
provides class-level voting terms and issue dates, with limited evidence on
when a particular voting ratio changed. For an exact meeting or record-date
vote denominator, verify the terms and eligible share counts in the applicable
proxy or charter. Reporting-period coverage varies by issuer and class.

[S&P Global Market Intelligence on WRDS](https://wrds-www.wharton.upenn.edu/pages/about/data-vendors/sp-global-market-intelligence/)
