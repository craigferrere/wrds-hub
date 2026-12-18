# One owner, every company

```r
find_owner("Carl Icahn")                       # SEC numbers that fit a name
owner_holdings("Carl Icahn", "2024-12-31")     # if several names fit, it asks
owner_holdings(921669, "2024-12-31")           # by SEC number: use this in scripts
```

Most owners take 10 seconds to 2 minutes. Very large ones can take longer.

## Which ID is stable?

**Use the SEC's owner number (CIK).** An owner keeps it at every company. LSEG's `insider_id` is less safe:
it was the same across companies for 94% of people but only 80% of funds and firms (3,295 random owners, since 2003).
On joint forms LSEG names one filer: a person appeared on only 13% of their own joint filings.

## Where the numbers come from

| Report | Who files it | Columns |
|---|---|---|
| Forms 3, 4, 5 | Officers, directors, owners above 10% | `insider_...` |
| Schedule 13D, 13G | Owners above 5% | `schedule_...` |
| 13F | Investment managers with $100 million or more, every quarter | `f13_...` |

Forms and schedules count if filed by your date. The 13F is for the last quarter-end on or before it, even if filed later.

`shares` and `source` come from whichever report is newest. The other columns let you compare.

## Co-reporters

- A block that several people report together is counted once. `co_reporters` lists the others.
- The search goes one step: forms the owner signed. It does not follow what co-reporters filed without the owner.
- If the owner files no 13F, it uses one by a co-reporter on at least a third of the owner's forms in the last five
  years of filings (Berkshire's for Buffett). That 13F may cover other people's money. See `attr(x, "filers_13f")`.
- `attr(x, "co_reporters")` lists everyone, with how often they filed together.

## What `status` means

| Status | Rule |
|---|---|
| current | Newest report shows shares and is a year old or less (two years for an officer or director) |
| probably sold | The newest report shows none, or a 13F that once listed the stock no longer does |
| unclear | The newest report is too old, or no number could be read |
| none reported | The newest insider form lists no shares, and no sale is seen (for example, a new director) |
| company gone | Not trading on the date |

`why` gives the reason. `note` says when two reports within a year of each other differ by more than 20%.

## How good is it?

**Funds.** We took 22 random owners who file 13F and hid their 13F, on December 31, 2019. Then we compared
the labels with the 13F. 17 owners had stocks to compare (379 in all).

| Label without 13F | 13F still lists the stock |
|---|---|
| current | 84% (118 of 141) |
| unclear | 52% |
| probably sold | 11% (5 of 44) |

When "current" came from a report under three months old, about 9 in 10 were still held. But share counts go stale
quickly: leaving out the two largest owners, only 42% of "current" counts were within 10% of the 13F. So keep
`include_13f = TRUE` when the owner files one.

We set the one-year and two-year rules after seeing this sample, so new owners may do a little worse.

**People.** 25 random officers and directors ran, at 13 to 20 seconds each. We did not check their numbers
against another source.

**Known owners.** Icahn at the end of 2024: Occidental is "probably sold" (forms alone show 73.6 million shares).
Buffett at the end of 2019: Phillips 66 is 227,436 shares (forms alone show 45.7 million).

## What to watch for

- **Not every share.** A stake under 5%, held by someone who is not an insider and files no 13F, appears nowhere.
- **13F leaves some things out:** many non-voting and foreign shares, short positions, and stakes kept confidential for a time.
  Baker Brothers' convertible shares at Atreca show in the insider forms but not in its 13F.
- **A 13F can be client money.** For Goldman Sachs or Vanguard it is not the firm's own stake.
- **Percent for foreign stocks can be too high.** The count may be of U.S.-traded shares only.
- **13D and 13G percents** can add shares not yet issued. See the [guide](schedule-13d.md).
- **A group's 13D or 13G.** `schedule_whose` says if the number is from the owner's own page or the group's largest page.
- **13F before mid-2013** comes from LSEG. Icahn's American Railcar shares for 2008 matched the filing exactly.
- **Co-reporters before mid-2003** cannot be checked: forms were mostly on paper.
- **Recent dates.** After CRSP's last day, share counts and trading status are from that day. A message says so.
