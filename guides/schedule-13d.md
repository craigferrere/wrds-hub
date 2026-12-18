# Owners above 5%: Schedule 13D and 13G

Anyone who passes 5% of a voting class must file. Owners who may seek control file **13D**. Passive owners, and many
owners from before an IPO, file the shorter **13G**.

```r
owners_13d("SGEN", "2020-12-31")                              # each owner's newest report
owners_13d("SGEN", "2020-12-31", forms = c("13D", "13G"))     # add 13G filers
get_13d("SGEN", "2020-12-31", look_back = 5)                  # every filing in five years
get_13d("1060736", "2020-12-31", id_type = "cik")             # SEC number
```

IDs: ticker, GVKEY, PERMNO, CUSIP, or SEC number (CIK). Only filings made by `date` are used.

## Which function?

| You want | Use | Looks back |
|---|---|---|
| Who owned how much on a date | `owners_13d()` | 15 years |
| How a stake changed over time | `get_13d()` | 5 years |
| Officers' and directors' holdings | `insider_holdings()` ([guide](insiders.md)) | |

To find a controller, use `insider_holdings()` and `owners_13d()` together, with both form types.

## Where the numbers come from

WRDS keeps the text of each SEC filing (`wrds_sec_search`, 1993 on). The functions read each filing's cover pages:
name, voting rows, total shares, percent. Nothing is fetched from sec.gov. `url` points to the filing so you can check.

## Columns to know

| Column | Meaning |
|---|---|
| `percent` | The largest percent on any page of the filing |
| `percent_at_most` | Adds shares that the group's members appear to hold alone. The true total is usually between the two. |
| `current` | Is this still 5% or more, and not repeated in someone's newer filing? |
| `years_old` | Age of the filing |
| `check` | Do the numbers agree? "ok", or what looks wrong |
| `status`, `quote` | `get_13d()` only: if no numbers could be read, one sentence that gives a percent |

## What to watch for

- **The percent counts shares not yet issued.** SEC rules add shares the owner could get within 60 days from options,
  warrants or convertible stock, so it can be well above votes held today.
- **Pages overlap.** A fund, its manager and its owner often report the same shares. Do not add up rows.
- **Old filings linger.** Someone who sold and never reported it still shows. Check `years_old`.
- **Two separate filings may be one owner.** Riverstone's Talen stake is two 13Gs: 19.8% and 12.7%.
- **Two classes.** A filing can have a page for each class, each with its own percent.
- **"Less than 1%" reads as 1.**
- **Footnote marks can stick to a number.** Lockheed's 28.7% of Terran reads 28.72, because footnote 2 follows it.
- **An amendment may show no numbers.** The last filing with numbers is then used, and `note` says so.
- **Company matching.** WRDS's CUSIP-to-SEC links hold mistakes (AutoZone under AutoNation). Links that do not match
  Compustat or the company's name are dropped. Look at `company` in `get_13d()` if something seems odd.

## How good is it?

| Test | Result |
|---|---|
| 1,280 random 13D filings, 1995 to 2026 | Numbers read from 97%. Of the pages read, 99.5% had both shares and percent. |
| 580 random 13G filings | Numbers read from 99% |
| 68 other 13D filings, one page each compared with the text by eye | 2 not read. 1 wrong percent (0.2 for 6.2), then fixed. |
| 51 freezeout deals, 680 filings | 8 not read. About 20 seconds. |

Most filings not read are amendments without a cover-page number.

On the 51 freezeout deals (the deal table is not in the public copy, because it contains licensed data), we looked for the buyer with 25% or more, 15 years back:

| Source | Found |
|---|---|
| Insider forms alone | 44 |
| Schedule 13D alone | 40 |
| Either | 48 |

Five buyers had no 13D. With 13G filings added, four of them appear: Convey (74.7), Trean (46.9), Thoughtworks (64.8)
and Talen (19.8 and 12.7). The three still under 25% in every source are Wegener, National Holdings and WM Technology
(19.5 to 21, against 32 once the founders' holdings are put together).

A match with LSEG's stake is less common: 25 of 51 are within 5 points. Either can be right. 13D adds convertible
shares, and LSEG sometimes has a stake from another date.
