# Corporate law and governance data directory

Use `catalog/tables.csv` and `catalog/columns.csv` for actual SQL names and
comments accessible to your account. The curated CSV contains starting leads,
not a claim that every product is subscribed or every field is available.

## Research map

| Research question | Starting products / search terms | Fields and design decisions to verify |
|---|---|---|
| Board independence, committees, director elections | ISS Directors; `director`, `indep`, `committee` | Director/company identifiers, meeting date, independence definition, board seat dates. |
| Takeover defenses, classified boards, governance provisions | ISS Governance; `governance`, `classified`, `poison`, `dual` | Provision effective date versus observation date; legacy/current file transitions. |
| Shareholder proposals and voting | ISS Voting Analytics; `proposal`, `vote`, `meeting` | Company vote totals versus fund-level votes; proposal IDs, management recommendations, vote denominator and meeting date. |
| Director networks and appointments | BoardEx / Altrata; `boardex`, `altrata`, `employment`, `director` | Person/company IDs, role start/end dates, committees and links. Avoid using future appointments in historical networks. |
| Executive pay and incentives | ExecuComp; `execcomp`, `anncomp`, `tdc`, `ceo` | Executive ID, GVKEY, fiscal year, CEO flags, pay components and ownership units. |
| Institutional ownership and concentration | Thomson/Refinitiv/LSEG 13F; `s34`, `13f`, `holding` | Manager IDs, CUSIP, shares, reporting date, filing date, restatements and coverage breaks. Reuse the existing ownership helpers. |
| Insider ownership and transactions | WRDS SEC / LSEG insiders; `insider`, `derivative` | Transaction date versus disclosure date, amendments, instrument type and beneficial ownership. |
| Oversight, disclosure failures and litigation | Audit Analytics; `restat`, `control`, `litigation`, `activism` | Event date versus disclosure date, CIK, case type, duplicates and observation unit. |
| Mergers and control transactions | LSEG SDC / Capital IQ; `sdc`, `merger`, `transaction` | Deal ID, announcement/completion dates, targets/acquirers and deal status. |
| Financial controls and security returns | Compustat / CRSP; `comp`, `crsp` | GVKEY/PERMNO, fiscal versus calendar timing, units, security classes, delisting returns and date-valid links. |

Discover actual SQL schemas rather than assuming vendor names equal schema
names. A refreshed catalog can expose legacy aliases and renamed products.
`wrds_search("boardex", what = "tables")` and
`wrds_search("altrata", what = "tables")` are complementary searches.

## Known starting tables

The adjacent curated CSV records columns seen in the package documentation or
your existing helpers. The live catalog is the authority for current presence
and types. An exact table's presence does not guarantee a column's semantics.

- `comp.funda`, `comp.fundq`: annual/quarterly fundamentals.
- `comp.company`: company header attributes; not a historical incorporation panel.
- `crsp.msf`, `crsp.msenames`: monthly observations and dated security identifiers
  already used by your ownership helpers. Check current CRSP format/coverage
  and whether legacy files satisfy the project's time period.
- `crsp.ccmxpf_lnkhist`: dated GVKEY–PERMNO linkage.
- `tfn.s34type1`, `tfn.s34type3`: manager filing vintages and holdings already used
  by your code. Confirm current availability and vendor coverage.
- `wrdsapps_link_crsp_ibes.ibcrsphist`: analyst/security linkage used by the package.

For ISS and BoardEx, discover the subscribed tables and verify the codebook
before choosing columns; the hub intentionally does not invent fixed mappings.

The initial live catalog also confirmed these exact governance-oriented tables:

| Schema | Tables to inspect |
|---|---|
| `risk_directors` | `rmdirectors`, `directors`, `dirnames` |
| `risk_governance` | `rmgovernance`, `gset`, `rm_gov_2010` through `rm_gov_2013` |
| `risk_proposals` | `proposals`, `proposals_legacy`, `chars_props` |
| `iss_va_shareholder` | `va_proposals`, `chars`, `chars_pro` |
| `iss_va_vote_us` | `vavoteresults`, `chars`, `chars_us` |
| `tr_sdc_ma` | `wrds_ma_details`, `wrds_ma_events`, `wrds_ma_competition`, `wrds_ma_advisors` |

For example, `wrds_columns("risk_directors", "rmdirectors")` returns the actual
saved variables and WRDS labels. Presence was verified on 2026-12-02; coverage,
research suitability and observation-level downloads were not tested.

## Matching rules to record per project

Keep identifiers as strings where leading zeroes matter. Match CUSIP/PERMNO,
GVKEY/PERMNO and director/company records within valid date windows. Distinguish
issuer-level records from securities, and filing vintages from reporting dates.
Inspect many-to-many joins and duplicates before aggregation. Missing holdings
or missing vote records need a coverage check before treating them as zero.

## Official source references

- [WRDS ISS linking guidance](https://wrds-www.wharton.upenn.edu/pages/wrds-research/database-linking-matrix/linking-iss-institutional-shareholder-services-with-thomson-refinitiv/)
- [WRDS ISS product overview](https://wrds-www.wharton.upenn.edu/pages/about/data-vendors/iss-esg/)
- [WRDS BoardEx product overview](https://wrds-www.wharton.upenn.edu/pages/about/data-vendors/boardex/)
- [WRDS data by concept](https://wrds-www.wharton.upenn.edu/documents/1830/Data_By_Concept_BROCHURE.pdf)
- [WRDS Audit Analytics overview](https://wrds-www.wharton.upenn.edu/documents/1446/AuditAnalytics_one_sheet_fWYjzwb.pdf)
- Local `../functions/wrds_ownership_helpers.R` and CRAN documentation linked in `cran-wrds.md`.
