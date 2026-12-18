# Quarterly 13F holdings

```r
owners <- get_owners("2024-12-31", cusip6, mergersample$targetcusip6)
owners <- get_owners(mergersample$announcement_date, cusip6, mergersample$targetcusip6)
```

Supply one date for the entire vector or one date per input. A quarter-end date selects that quarter. A date between quarter ends selects the preceding calendar quarter end. `requested_date` and `report_date` show both dates in the output.

```r
get_owners("2024-12-31", cusip8, "03783310")
get_owners("2024-12-31", permno, c(14593, 10107))
get_owners("2024-12-31", gvkey, "001690")
get_owners("2024-12-31", c("037833", "594918104"))  # infer CUSIP length
```

Identifier types can also be quoted. Keep CUSIPs as character strings to preserve leading zeros. CUSIP6 finds every reported eight-character security code with that prefix, which can include several share classes or instruments. CUSIP9 uses the first eight characters. PERMNO uses CRSP security history and GVKEY first uses the CRSP–Compustat link. The lookup uses links valid on the reporting date.

The result contains positive positions from WRDS's LSEG/Thomson S34 feed, with manager number and name, shares, voting authority fields, security CUSIP, and vendor file date. `input_index` refers to the original target row, including when the same target occurs more than once. Keep security classes and overlapping manager reports in mind before aggregating.

```r
attr(owners, "coverage")
```

Coverage lists every input, including missing or invalid inputs, unavailable quarters, and targets with no matching positions. An empty result can reflect data coverage or linkage gaps. An unavailable quarter generates a warning. The lookup uses the requested reporting quarter directly.

The first vendor file date per manager and quarter is the default, consistent with the existing S34 ownership helpers. Use `vintage = "latest"` for the latest file date per manager and quarter. Reporting dates describe when shares were held. To establish which holdings had been publicly disclosed before a merger announcement, use SEC filing timestamps and amendment rules. S34 file dates are vendor metadata. The feed covers reporting managers and securities included in its dataset. [WRDS ownership data overview](https://wrds-www.wharton.upenn.edu/documents/1414/WRDS_Ownership_Data.pdf#page=6)

Restart RStudio to load the helper automatically, or reload the hub in the current session with `source(file.path(getOption("wrds.hub"), "R", "startup.R"))`. Run `wrds_help()` to see both the company identifier and ownership shortcuts.

## Manager families

```r
get_manager_families(c(9385, 90457), "2024-12-31", brand_proxy = TRUE)
owners_with_families <- add_manager_families(owners, crosswalk = "manager-families.csv")
```

The crosswalk can be a data frame or CSV with `manager_number`, `family_id`,
`valid_from`, `valid_to`, and `source`. Dates are inclusive. An empty
`valid_to` leaves the end open. Unmapped or conflicting assignments receive
`NA`. The optional `brand_proxy = TRUE` applies seven MOOM name rules to
otherwise unmapped managers and labels them `BRAND:…`. Use those for sensitivity
analysis. Pass reviewed crosswalks for a historical family study.

`add_manager_families()` reuses the reporting names and dates in a
`get_owners()` result. It adds family ID, basis and source while keeping one row
per original holding. `owner_breadth()` uses FactSet's separate family
definitions. For family ownership totals, resolve overlapping manager reports
before summing shares. [Family source notes](wrds-guidance/owner-families.md)

## Compare owner composition

```r
before <- get_owners("2024-09-30", permno, 14593)
after <- get_owners("2024-12-31", permno, 14593)
out <- compare_owner_snapshots(before, after)
out$summary
out$positions
```

`wrds_help("ownership_composition")` lists the comparison helper. It accepts
`get_owners()` results or existing manager-level holdings. It recognizes
`manager_number` or `mgrno`, and uses `shares_adj` when both inputs supply it.
Put both snapshots on the same share basis before comparing them. Pass
`id_col = "family_id"` to compare holdings after applying a family crosswalk.

With complete reporting, a missing position is zero. Positive to zero is an
exit, zero to positive is an entry, and positive at both endpoints is a stay.
The helper aggregates repeated IDs before classifying them. An input explicitly
marked as an unavailable S34 quarter raises an error.

Use `by = c("deal_id", "permno")` to compare many deal securities at once.
Each group can have one reporting date per endpoint. Groups present in either
input are kept. Supply `tso_before` and `tso_after` as positive counts or as
column names, such as `"TSO"`, to decompose the change in ownership percentage
into share flows and changes in total shares outstanding.

The summary includes Jaccard overlap of positive holders and cosine similarity
of their share positions. Jaccard is zero when only one side has holders and
undefined when both sides are empty. Cosine is undefined when either side is empty.

## Which ownership functions to use

| Task | Function or workflow |
|---|---|
| Pull the holders of selected securities | Start with `get_owners()`. It already selects the manager vintage and handles dated links for PERMNO and GVKEY inputs. |
| Retrieve manager reporting spells and quarterly manager counts | Use `pull_tfn_manager_vintages()`. A targeted holdings pull omits managers with no position in those securities. |
| Pull large exact-CUSIP batches or resume a Parquet pull | Use `pull_tfn_first_vintage_holdings()`. It supports separate date and CUSIP batches and can retain nonpositive rows. |
| Process a raw bulk chunk | Use `process_13f_holdings_chunk()`. It calls `map_holdings_to_permno()`, `adjust_13f_shares()`, and `aggregate_13f_holdings()` in order. Call the individual steps to inspect links, split factors or manager totals. |
| Finish a chunked ownership panel | Use `combine_13f_aggregates()` to consolidate intermediate manager totals, then `build_io_firm_quarter_panel()` for ownership ratios and concentration against the CRSP denominator. The combined `n_cusips` adds the chunk counts. For a global distinct count, keep CUSIP-level rows until after combining the chunks. |

## Missing large owners

`get_owners()` and `pull_tfn_first_vintage_holdings()` warn when a large owner has no
holdings of any stock in a quarter. Selling one stock does not trigger it.

```r
missing_owners("2026-03-31")            # the details
options(wrds.check_owners = FALSE)      # turn the warning off
```

- **Large** means at least 1% of all reported shares, in 100 or more stocks, in any of
  the four quarters before. Smaller owners can be missing without a warning.
- **`came_back`** says whether the owner reported any holdings in the next four quarters.
  "Yes" often means missing data, but not always: Barclays sold its fund business in
  2009 and later reported a smaller set of holdings under the same number.
- The owner may also have closed, merged or changed its number.
- An owner that is only partly missing is not caught.
- **BlackRock is missing in the first two quarters of 2010.** See [known data problems](wrds-guidance/data-problems.md).
- The first check of a quarter adds about 5 to 10 seconds. Later ones are quick.
