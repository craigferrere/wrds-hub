# WRDS guidance: grouping 13F owners into families

Read on WRDS on December 2, 2026. These are notes in my own words. Links need a WRDS sign-in.

## Main points

1. I found no official WRDS rule for grouping owners into families.
2. WRDS does host one research team's code that groups them. It uses the same FactSet tables as
   `owner_breadth()`.
3. FactSet changes old records when owners merge. Family counts for past years can be wrong.

## Web pages read in full, except where noted

### Code by Ferreira, Matos and Pires (April 2024)

[Page](https://wrds-www.wharton.upenn.edu/pages/support/manuals-and-overviews/factset/ownership-lionshares/factset-stock-ownership-tool-sas-code/).
I read the company-level program in full and the start of the security-level program.

- It adds together owners that FactSet puts under one institution, using
  `own_ent_13f_combined_inst`.
- It uses FactSet's top parent only to mark the Big Three:
  Vanguard `002FYS-E`, BlackRock `002HJD-E`, State Street `000WX2-E`.
- It fills in missing reports with the owner's last report, for up to 7 quarters.
  **`owner_breadth()` does not fill in missing reports.**

### FactSet Ownership overview

[Page](https://wrds-www.wharton.upenn.edu/pages/support/manuals-and-overviews/factset/ownership-lionshares/ownership-overview/)

- When one owner buys another, FactSet can add the old holdings together under the buyer's ID.
  The page's example is Schroders and Cazenove, 2013.
- After that, you cannot tell the two apart.

### FactSet Ownership research review (written April 2012)

[Page](https://wrds-www.wharton.upenn.edu/pages/support/manuals-and-overviews/factset/ownership-lionshares/lionshares-research-overview/)

- It also says merged owners can be combined before the merger happened. Its example is
  Merrill Lynch and Bank of America.
- FactSet may report related owners as one. Its example is the two Fidelity companies.
- It warns that one FactSet package covers only companies still trading. It describes old tables.
  See "Checks on our data" below.

### Ownership, concentration and breadth, Thomson data

[Page](https://wrds-www.wharton.upenn.edu/pages/wrds-research/applications/institutional-ownership-research/institutional-ownership-concentration-and-breadth-ratios-ciz/).
I read most of it; the last lines were cut off.

- It works by manager number and does not build families.
- **Its "breadth" is how many owners hold a stock. Ours is how many companies a family holds.**
- It uses the first version of each report, as `get_owners()` does.

### Table descriptions

- [Top parents](https://wrds-www.wharton.upenn.edu/data-dictionary/factset_common/edm_standard_entity_structure/):
  each owner and its top parent. No dates.
- [Combined filers](https://wrds-www.wharton.upenn.edu/data-dictionary/factset_own/own_ent_13f_combined_inst/):
  each filer and the institution FactSet puts it under. It says whether the link is active. No dates.
- [Separated filers](https://wrds-www.wharton.upenn.edu/data-dictionary/factset_own/own_ent_13f_subfiler_inst/):
  owners FactSet took out of someone else's 13F.

## PDFs read in full

The copies are in `pdfs/`.

### FactSet methods (2015 version)

- FactSet's data files include owners and companies that no longer exist.
- When one company buys another with stock, FactSet can add the target's old owners to the
  buyer's past records. This is in the "adjusted" data only. See the check below.
- Shares reported by one owner may be assigned to its parent or a related owner.
- If an owner stops listing a stock, treat it as sold.
- FactSet has its own trading label, `turnover_label`. It is not the Cox, Mondino and Thomas
  measure: its "Very Low" is below 25% a year and its "High" starts at 100%.

### Thomson 13F data: three notices

More on these is in [data-problems.md](data-problems.md).

## Checks on our data

### Linking an S34 reporting manager

The signed-in [WRDS S34 linking article](https://wrds-www.wharton.upenn.edu/pages/support/support-articles/lseg/institutional-holdings-s34/linking-13f-to-crsp-or-compustat/) describes `MGRNO` as a proprietary manager identifier. The S34 manager name can help identify a filer in SEC 13F data. The separate `wrdssec.wrds_13f_link` table carries manager-to-CIK candidates and match quality fields. Its SQL schema has no validity dates. A candidate CIK identifies a filer and needs independent evidence before assigning historical family membership.

The signed-in LSEG Global Ownership [Owner Information](https://wrds-www.wharton.upenn.edu/pages/get-data/lseg/ownership/owner-information/) query accepts a CIK and shows a parent owner code. SQL equivalents are `trown.owninfo.cikcode`, `ownercode`, and `p_ownercode`. That table has no validity dates. The separate [Institutional Holdings (Type 2)](https://wrds-www.wharton.upenn.edu/pages/get-data/lseg/ownership/institutional-holdings-type-2/) query provides parent-level holdings. Its SQL table `trown.wrds_ownholddet_type2` includes report dates, quarter ends, and parent owner codes. Parent owner codes belong to the LSEG Global Ownership namespace. Check the vintage of the parent classification before making historical assignments.

A December 2024 check of S34 Type 1 found a populated `PERMKEY` on 102 of 8,020 rows. Those 102 values were distinct in the quarter. This field supplies little coverage for family grouping.

I ran these checks on December 2, 2026.

**Agreement.** The research team's grouping stops at the institution. To compare, I added that
institution's top parent. Percentages are shares of all reported value.

| Quarter | Owners placed in a different family | Share of value |
|---|---|---|
| December 2008 | 109 of 3,231 compared | 1.2% |
| December 2015 | 100 of 4,653 compared | 1.2% |
| December 2025 | 64 of 7,054 compared | 0.8% |

The Big Three IDs match ours. Some of these differences are only labels: the same owners
grouped under another ID.

**Owners grouped too broadly (fixed December 2, 2026).** FactSet treats some governments as a
parent. It put CalPERS and CalSTRS in one family, "State of California." Ohio, Texas, Canada
and others had the same problem. `owner_breadth()` now uses FactSet's smaller grouping for
these owners. The fix moved owners holding 3.5% to 4.4% of reported value in the five
quarters checked (2003, 2008, 2015, 2020, 2025). No other owner changed families.
The agreement figures above are from before this fix.

**Past years.** In December 2008, `owner_breadth()` puts $475 billion held by BlackRock
Institutional Trust (then Barclays Global Investors) in the BlackRock family. BlackRock did not buy
it until December 2009. The research team's tables have no dates either, so switching
would not fix this.

**Companies that disappeared.** The table `owner_breadth()` uses does include them:

| Quarter | S&P 500 members that later disappeared | Found |
|---|---|---|
| December 2003 | 212 | 212 |
| December 2008 | 156 | 156 |
| December 2015 | 89 | 89 |

Among all US common stocks on the main exchanges that later disappeared, 98% to 99.7% were found.

**Stock mergers.** I checked three 2009-2010 mergers as of December 2008: XTO and Exxon,
Schering-Plough and Merck, Wyeth and Pfizer. Owners' old shares were not added to the buyers.
Adjusted and reported share totals matched for all six companies. In four quarters (2003, 2008,
2015, 2025), no row had adjusted shares without reported shares.
