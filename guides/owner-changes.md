# Who sold, who stayed, who arrived

```r
x <- owner_changes(13134, "2015-12-31", "2016-03-31")   # one row per 13F manager
portfolio_size(data.frame(mgrno = 12873, rdate = as.Date("2015-12-31")))
split_factor(13134, "2016-05-24")
cusip_history(13134)
```

| `role` | Held before | Held after |
|---|---|---|
| `exiter` | yes | no |
| `stayer` | yes | yes |
| `entrant` | no | yes |

- Share counts are adjusted for splits, so the two quarters compare.
- Divide by `split_factor(permno, date)` for the count on that date.
- `portfolio_size()` counts the different stocks a manager held. Add a `group` column to count a family once.

**No 13F is not the same as no shares.** Some managers skip a quarter in the data. They look like
they left or arrived. Example: Norges Bank is missing in 2017-09-30, 2021-03-31, 2022-03-31 and others.
`missing_owners("2021-03-31")` lists the large ones.
