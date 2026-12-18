# Insider ownership

Insiders are officers, directors and owners of more than 10%. They report to the SEC:

- **Form 3:** the first report, when someone becomes an insider.
- **Form 4:** a change, such as a sale or a stock award.
- **Form 5:** a yearly report of anything not already reported.

Form 144 is different. It announces a plan to sell. It is not included.

## Three functions

```r
get_insiders("SGEN", "2019-12-31")                        # every form in the 5 years before
get_insiders("SGEN", "2019-12-31", look_back = 10)        # 10 years before
get_insiders("SGEN", "2019-12-31", look_back = "all")     # everything before
get_insiders("SGEN", "2019-12-31", start = "2019-01-01")  # a date range

h <- insider_holdings("SGEN", "2019-12-31")               # what each insider held that day
attr(h, "totals")                                         # percent of the whole company
attr(h, "class_totals")                                   # percent of each share class
attr(h, "proxy_check")                                    # executives compared with proxy statements
attr(h, "coverage")                                       # what was found for each company

f <- fill_insider_gaps(h)                                 # add shares only the proxy statement shows
attr(f, "gaps")                                           # what was added, what was not, and why
```

The first two take one company or many, with one date for all or one date each. IDs work as in
`get_prices()`. A ticker must be the one used on that date: `"FB"` in 2012, not `"META"`.

Dates use the day the form was filed, so a form filed after your date is never used.

To follow one person or fund across companies, use [`owner_holdings()`](owner-holdings.md).

## How `insider_holdings()` works

1. **Latest report.** It keeps each person's newest report, by class and by direct or indirect.
   "Newest" goes by the trade date. A correction filed late can describe an old trade.
2. **Splits.** It adjusts reported shares to your date with CRSP.
3. **Each block once.** Repeats stay in the table, marked `counted = FALSE` with the reason in `why_not`.
4. **Shares outstanding.** `percent` is the share of the whole company, every class counted.
   `percent_of_class` is the share of one class and is blank if that class does not trade.

| Not counted | Why |
|---|---|
| Same block as someone else | They signed the same form at this company. The newest report counts. |
| Same exact number as someone else | 10,000 shares or more, at least one indirect |
| Same exact number, direct and indirect, one person | The shares probably moved from one to the other |
| Nearly the same number as another owner | Both own 10% or more and are within 1% (0.1% if both are people) |
| Over 100% of the company | One owner's two lines, or two owners, cannot both be right |
| Related name, when the total is over 100% | Funds such as General Atlantic's, listed twice |
| More than the untraded shares left | A class cannot have more shares than exist. Newest reports count first. |
| Class is larger than the company | Votes only, no claim on profits, such as Rocket Companies' Class D |
| Not part of the company's share count | Such as a convertible award |
| Same class as this person's newer line | The same shares reported two ways |
| More than all shares outstanding | An error in the form or the data |
| No class or direct/indirect given | Old records, when the person has a fuller line |

A person's own direct shares always count separately from a joint block.

**The one-tenth rule.** A person's indirect line replaces a joint fund's block only if it is at least a tenth as
big. Otherwise it is probably a spouse's shares, and both count. The cutoff is a guess: the fund may really have
sold. When the small line is newer, `review` marks both lines, a warning names the company, and
`attr(h, "judgment_calls")` shows the total each way. The flag fired for 2 of 74 deals, both Steel Connect.
Other cutoffs (10%, 1%, 0.1%) are guesses too; `why_not` says when they were used.

**Companies not in CRSP,** such as those traded over the counter, use Compustat's share count and splits.
Options and unvested awards are left out.

## Two or more classes of stock

Meta's Class B does not trade, but each share has the same claim on profits as Class A and turns into
one Class A. So it counts the same. The company's total share count comes from Compustat, which includes
every class. CRSP gives the traded classes on your date.

- **Not all classes are equal.** A traded class that sells for much more than another counts for more.
  One Berkshire A counts as 1,500 B.
- **Untraded classes are assumed equal,** one for one, unless the form gives another rate.
- **A class can have votes only.** It is left out when it is larger than the company's own share count.
  Owners like these may hold units of a partnership below the company. Those units are not counted.
- **The untraded count is from the last quarter reported by your date.** A later change is missed.

Forms for an untraded class list one account (such as one trust) at a time. The function follows each
account's balance. Some accounts may have no recent form, so the total can be low. For Mark Zuckerberg on
June 30, 2024, it finds 299 million shares (11.8%); the proxy statement says 345 million. You get a warning
when forms show far fewer shares than the newest proxy statement in ExecuComp.

## Filling gaps from proxy statements

`fill_insider_gaps()` adds the missing shares as their own rows, marked `kind = "proxy"`. It never changes
the rows from forms. A gap is filled when it is over 1% of the company and over 10% of the proxy number.

The proxy number is adjusted for splits and for trades reported since. Only proxies filed by your date are used.

| Company and date | Before | After | Why |
|---|---|---|---|
| Meta, June 30, 2024 | 11.9% | 13.7% | Zuckerberg: 45 million shares added |
| Skechers, June 30, 2024 | 5.5% | 14.6% | Robert Greenberg: 13.7 million added |
| Hyatt, June 30, 2024 | 59.0% | 59.0% | Thomas Pritzker: not added, same size as a trust already counted |
| Universal Health, March 31, 2019 | 9.3% | 9.3% | Alan Miller: not added, may share with Marc Miller |

A gap is **not** filled when:

- it is about the same size (within 5%) as another insider's shares;
- the person files jointly with someone already counted;
- a relative with the same last name may hold the same shares;
- it would pass 100% of the company, or the untraded shares left.

Limits:

- ExecuComp covers top executives at about 3,500 companies, mostly larger ones. Directors and outside owners are not filled.
- The count day is a guess: 30 days before the proxy was filed.
- A proxy can include shares a person only votes. Look at `attr(f, "gaps")` before relying on a large one.

## Joint filers (co-reporters)

One form can be signed by several people for the same shares. LSEG, our source, keeps only the
first name. So the same block can appear under different names over time.

Example: Baker Brothers' block at Seattle Genetics was first listed under Felix Baker (45.9
million shares, 2016) and later under Baker Bros Advisors (50.1 million, 2019). Counting both would
add 27% of the company twice.

The SEC's own filing records list everyone who signed. The function matches each LSEG form to its
SEC filing by company, day and name. In a test of 60 companies, 98% matched from mid-2003 on.
Before that, most forms were on paper and cannot be checked; the function warns you.

## How good is it?

We compared 390 executives with their 2018 proxy statements (from ExecuComp). The middle result
equals the proxy count exactly. 66% are within a quarter of it. The rest differ partly because the dates differ
and because proxies may count other share classes and other shares.

### Test on merger freezeouts

We ran the 51 candidate deals from the "MOOM tested" screen on the day before each announcement and compared the
buyer's shares with LSEG's prior stake (PHDA). Buyers were matched to insiders by hand.
The deal table is not in the public copy, because it contains licensed data.

| | 5 years back | 15 years back |
|---|---|---|
| Buyer shown with 25% or more | 39 of 51 | 44 of 51 |
| Within 5 points of LSEG | 26 of 51 | 29 of 51 |

As a check, 300 ordinary Delaware mergers were run; 274 had usable forms. None showed the buyer with 25% or more.
In those, buyers were matched by name, so a buyer using a new company's name could be missed.

Use a 15-year look-back to find a controller. Owners who never trade file once and then go quiet: Liberty at HSN,
Geneve at Independence Holding, JBS at Pilgrim's Pride. But old holders are more likely to linger too.

**Forms alone do not settle a freezeout.** Nine deals first came in under 25%. We read SEC filings (and, for two,
a court opinion and a press release) to see why. The links are in the deal table.

| Deal | LSEG | Function now | Outside source | Why |
|---|---|---|---|---|
| Bally's | 25.4 | 26.5 | 26.4 | Fixed. CRSP's share count was out of date. |
| United Capital | 94.0 | 93.4 | 94 | Fixed. There was no recent share count. |
| WM Technology | 40.1 | 9.4 | 32 | Now warned. The founders' Class V is not in the share count. |
| CoSine | 79.7 | 23.7 | 80.3 | Forms stop in 2011. |
| iGo | 45.8 | 16.7 | 44.7 in 2013 | Forms stop in 2013. |
| SORL | 58.8 | 5.9 | 58.9 | We found the chairman's shares only in Schedule 13D. |
| Terran Orbital | 29.1 | 6.9 | 7.2 | LSEG's figure fits one that adds warrants and convertible notes. |
| Wegener | 51.6 | 0 | not found | The buyer was to get its 51% in this deal. |
| National Holdings | 43.7 | 4.8 | 24.0 | LSEG has the 2018 date, but a stake close to the 2021 one. |

"Function now" uses 15 years. Preferred stock and partnership units are left out. LSEG deal CUSIPs can be placeholders
(GGP, Agiliti), so check `attr(h, "coverage")` for companies not found.

**Add Schedule 13D.** [`owners_13d()`](schedule-13d.md) reads those filings. With it, 48 of the 51 buyers show 25% or more, up from 44.

### Rules that came from these deals

- **CRSP count out of date.** Compustat's count is used only for a company with one traded class, when the two agreed
  the quarter before, CRSP has not moved since, and they now differ by more than 1%. On ten dates, Compustat was closer
  to CRSP's next count in about 85% of such cases. It is less sure when Compustat is 5% to 10% lower (16 of 27 right),
  and it looks wrong for Caesars in 2019. `company_shares_note` shows both counts.
- **Splits CRSP misses.** CRSP keeps placeholder rows (status X) while a stock trades elsewhere, with no price and an old
  share count. These are ignored. Compustat's split factors cover those years. This cut SWK Holdings from 139% to 80%.
- **Stopped reporting.** The last known Compustat count is used, with a warning, unless the company is gone.
- **Several holdings on one form.** If none is a trade, the largest is kept. It may already be the total.
- **Uncounted classes.** `attr(h, "uncounted_classes")` lists classes such as WM Technology's Class V, and the percent if
  they convert. That percent leaves out other people's convertible shares, so it runs high. Do not add classes
  together: some, such as Endeavor's X and Y, may overlap.

## What to watch for

- **Old reports.** People often leave without a final form. `years_old` shows each report's age.
  Totals also show the percent that is more than 2 years old.
- **Look-back length.** In 79 companies covered by ExecuComp, in March 2019, insiders' average share was 14% with 5
  years, 17% with 10, and 36% with everything. Much of the increase was people long gone. (Measured before untraded classes were counted.)
  But 5 years can miss a founder who filed once and never traded.
- **Missing parts.** LSEG adds up indirect holdings. A later form that lists only some trusts can
  make a person look smaller. A fund that sells part of a block may report only its own piece.
- **Reports above 100%.** The function warns you. It usually means old forms, or owners who filed separately.
- **Shares of a company that no longer trades** are flagged.
- `role` explains only LSEG's common codes. `role_code` has all of them.

## When a stock began

CRSP gives a first trading date for every stock, so Jay Ritter's IPO data are not needed for that.
Ritter's founding years would be useful for company age.

## Why not the other sources

- WRDS's own SEC insider data is better for joint filers, but our account cannot open it.
- FactSet has insider trades since 2003 and SEC filing numbers. It also lists mostly one
  owner per form.

## Notes from WRDS

From WRDS's overviews of the LSEG and WRDS insider data, read December 2, 2026. About 7.5% of forms have
more than one owner, mostly private equity and venture capital. LSEG also edits some records and marks its
confidence in `quality_code`. Coverage starts in 1986 and is thin in the early years.
