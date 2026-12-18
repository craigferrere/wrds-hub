# Find a company's identifiers

## Choose a company from a list

```r
ford <- pick_company("Ford")              # shows a numbered list; type a number
both <- pick_company(c("Ford", "Apple"))  # asks once per name
ford <- pick_company(gvkey = "004839")    # no question: use this in saved scripts
```

You get one row per company: name, ticker, status, GVKEY, PERMNO, six-digit
CUSIP and CIK. At the question, type a number, `m` for more, another name, or
`0` to skip. Skipped names stay in the result, marked "skipped".
`permno` is the main listing; use `get_links()` for every share class.
Compustat and CRSP coverage decides which companies can appear.

## How results are ranked

Identifier matches come first, then a ticker in use today. Next come names and
former tickers, plus up to 20 points
for the largest market value the company ever reached (CRSP). If nothing fits
well, similar spellings are tried. A number can match two kinds of identifier:
`037833` is both a GVKEY and a six-digit CUSIP, so both companies are listed.

## Link known identifiers exactly

```r
links <- get_links(mergersample$targetcusip6, "2024-12-31", id_type = "cusip6")
get_links(c("001690", "012141"), "2024-12-31", id_type = "gvkey", to = c("permno", "cik"))
```

`get_links()` accepts one date for all inputs or one date per input. It uses the
specified date directly. The default `to = "all"` returns unique identifier
pairs for each input row and matched input type. If you omit `id_type`, it tries
matching the value exactly as a GVKEY, PERMNO, PERMCO, CIK, CUSIP6, CUSIP8,
CUSIP9, ISIN or ticker, where the format fits and the source supports it.
Use an explicit type when you know it. The same six digits can match a GVKEY
and a CUSIP6 from different companies. Supply CUSIPs as strings to keep leading
zeros. Issue tags such as IID require a company key and are output fields.

`attr(links, "evidence")` gives the seed source, output source, date bounds,
and quality flags. `attr(links, "coverage")` lists the status of every input,
and `attr(links, "diagnostics")` lists source errors. Source queries are batched
by date. Each result is a link observed in the supported WRDS tables, which
include the CRSP CIZ security history and the vendor tables documented below.
An issuer can have multiple securities. A CUSIP6 covers all matching CUSIP8
issues in the dated CRSP history. Identifier values can also be reused over
time. The helper follows the initial exact match through CCM and then queries
vendor records by the resulting issuer and security keys.

The date applies to sources with validity intervals. Current headers and other
undated records carry `dated_path = FALSE` when used in a path. For links based
entirely on dated tables, pass `include_undated = FALSE`.

## Search by company name

```r
get_identifiers("Apple")
```

This searches WRDS company names, CRSP name history, security tickers and known
identifiers, ranks candidates, and follows vendor linking tables. It prints the
candidate list and an identifier summary for the highest-ranked candidate.
Different companies remain separate. Search scores are ranking heuristics,
not calibrated probabilities or permission to combine records.

## Keep and inspect a result

```r
apple <- get_identifiers("Apple")
apple                              # candidate list and top-candidate summary
apple$candidates                   # choose the intended issuer
apple$identifiers                  # long table with source, dates, paths and flags
apple$links                        # original header/security/link records per candidate
apple$discovery                    # original search hits and alias/link evidence
apple$diagnostics                  # matches, missing permissions, timeouts and limits

# Resolve an ambiguous query by specifying the intended GVKEY.
apple <- get_identifiers("Apple", gvkey = "001690")

# Other input types; always quote identifiers to preserve leading zeroes.
get_identifiers("AAPL")
get_identifiers("001690")
get_identifiers("0000320193")
get_identifiers("037833100")
get_identifiers("US0378331005")
get_identifiers("14593")

# Restrict all dated links/name records to a date.
historical <- get_identifiers("AAPL", as_of = "2010-01-01")

# Use an existing connection explicitly in reproducible scripts.
con <- wrds_start(reference = FALSE)
apple <- get_identifiers("Apple", con = con, gvkey = "001690")
wrds_stop()
```

`as_of` restricts dated source intervals, using inclusive bounds and leaving
missing end dates open. Current headers, security masters and the BoardEx link
have no usable validity window in these tables; they remain included with
`date_basis = "undated/current vendor record"`. They are **not validated as
historically applicable** by `as_of`. For a strictly historical identifier list:

```r
historical$identifiers |>
  dplyr::filter(date_basis == "source/link interval")
```

## Coverage and linking

| Source | Identifier evidence |
|---|---|
| `comp.company`, `comp.g_company` | GVKEY, CIK, EIN and issuer names |
| `comp.security`, `comp.g_security` | GVKEY + IID, ticker, CUSIP, ISIN, SEDOL, current IBES ticker |
| `crsp.stocknames_v2` | Historical names, tickers, CUSIP8, PERMNO, PERMCO and name-date windows |
| `crsp.ccmxpf_lnkhist` | Dated GVKEY/security links, raw LIID, link type and primary flags |
| `wrdsapps_link_crsp_ibes.ibcrsphist` | IBES ticker and historical CUSIP8 via PERMNO, dates and score |
| `wrdsapps_link_crsp_comp_bdx.bdxcrspcomplink` | BoardEx company ID via GVKEY; preferred/duplicate/score flags |
| `wrdsapps_link_crsp_factset.fscrsplink` | FactSet entity/security/regional/listing identifiers and dated PERMNO links |
| `ciq_common.wrds_gvkey` | Capital IQ company ID via GVKEY, dates and primary flag |
| `wrdsapps_link_crsp_optionm.opcrsphist` | OptionMetrics SECID via dated PERMNO links, with score |

The helper uses a bounded traversal rather than merging an entire identifier
graph. It reconciles CRSP discovery hits to GVKEYs using overlapping name/CCM
windows. It preserves all retrieved CCM records but follows only positive
PERMNOs with link types LC/LU/LS to other vendors. It retains secondary-security
links and weaker vendor scores in the output for review. It does not treat a
shared PERMCO, a similar name, or a six-digit issuer CUSIP as sufficient to merge
separate candidates. When a GVKEY reaches another vendor through PERMNO, the
reported date window is the intersection of the CCM and vendor/name windows.

Every evidence row identifies the candidate, identifier type, identifier value,
source table/field, validity bounds, date basis, match path and quality flags.
Raw source rows preserve additional information such as share class and security
status. An IID must be interpreted with its GVKEY; `ccm_liid` is CCM's issue tag
and may include special tags such as `00X`. Security-master records may include
multiple issues and depositary instruments; they are not interchangeable legal
entities. Inspect the raw source before choosing a research linkage.

The helper supplements the CRAN package with:

```r
wrds_link_ccm_history(con, gvkey = "001690", as_of = "2010-01-01")
wrds_link_ccm_history(con, permno = 14593)
wrds_link_ibes_history(con, permno = 14593, as_of = "2010-01-01")
```

These query the existing WRDS link tables directly and filter on the server.
They preserve raw open-ended dates and source quality fields. They supplement
`wrds::link_ccm()` (which fills missing end dates) and `wrds::link_ibes_crsp()`
(which does not accept a PERMNO restriction). No CRAN package files are modified.
The wrappers retrieve at most `max_rows + 1` rows so the main helper can detect
truncation; the main helper keeps at most `max_rows` per expanded source.

## Controls and limits

- `max_candidates = 5`: expand up to five ranked candidates. Increase to see
  more ambiguous issuers, or select one with `gvkey = "..."`.
- Discovery reads at most 200 hits per source, best matches first. A capped source
  is marked `truncated`; a candidate limit is marked `limited` in diagnostics.
- `max_rows = 10000`: cap each expanded source per candidate, with truncation
  reported. Increase deliberately when investigating large histories.
- `fuzzy = TRUE`: if nothing fits well, also search for similar spellings.
- `include_global = TRUE`: include Compustat Global company/security masters.
- `sources`: select registry names (`company`, `global_company`, `security`,
  `global_security`, `crsp_names`, `ccm`, `ibes`, `boardex`, `factset`,
  `capital_iq`, `optionmetrics`). Include at least one discovery source. CCM is
  always attempted as the connecting bridge, even if omitted from `sources`.
- `timeout_ms = 60000`: timeout per SQL statement. The previous connection
  timeout is restored after the lookup, including when it fails.

This is broad identifier discovery across these supported tables, not a claim
to cover every identifier on WRDS. Missing subscriptions, absent links, obsolete
names, source limits and timeouts can prevent discovery. Check `$diagnostics`.
Director/person IDs, voting proposal IDs and SDC deal IDs are different entities
and are not inferred as company identifiers. No query text or results are sent
to an external AI service, and results are not automatically cached to disk.

## Validation

Live checks on 2026-12-02 found Apple Inc's GVKEY `001690`, CIK `0000320193`,
PERMNO `14593`, PERMCO `7`, BoardEx company ID `2355`, Capital IQ company ID
`24937`, FactSet entity ID `000C7F-E`, IBES ticker `AAPL`, and OptionMetrics SECID
`101594`. Also tested `AAPL` at 2010-01-01 and an unpadded CIK query (`320193`).
These are discovery results; review evidence and dates for each intended use.

Offline regression tests cover alias ranking, ambiguous issuers, leading zeroes,
SQL quoting, date-window intersections, open-ended links, failed optional
sources, empty results and the orchestration of linking queries.

Run from `research-tools`:

```sh
Rscript --vanilla wrds-hub/tests/test-identifiers.R
```

## Official linking references

- [WRDS database linking tool](https://wrds-www.wharton.upenn.edu/pages/wrds-research/database-linking-matrix/database-linking-tool/)
- [CRSP–Compustat linking](https://wrds-www.wharton.upenn.edu/pages/wrds-research/database-linking-matrix/linking-crsp-with-compustat/)
- [FactSet–CRSP linking](https://wrds-www.wharton.upenn.edu/pages/wrds-research/database-linking-matrix/linking-factset-with-crsp/)
- [WRDS linking-suite overview](https://wrds-www.wharton.upenn.edu/pages/analytics/)
