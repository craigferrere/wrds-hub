# Splits and share counts

What WRDS says, and what we found when we tested it. Read and tested December 3, 2026.

## In short

| WRDS says | Our test | Verdict |
|---|---|---|
| CRSP's share factor adjusts for splits | It matched the jump in shares for 96% of 5,551 splits, 2005–2025 | Right |
| Use separate factors for prices and shares | They differed for 4% of stocks on June 30, 2015 | Right |
| Thomson states late 13F filings in terms of the **filing** date | 177 late filings across a split: 88 in new terms, 5 in old, rest unclear | Right |
| CRSP's share count is less accurate than Compustat's daily count | Compared with company reports at quarter-end, CRSP is closer | **Misleading** |
| Compustat's `cshoq` covers every class | Fits the class totals we checked | Right |

## CRSP or Compustat?

[WRDS found](https://wrds-www.wharton.upenn.edu/pages/wrds-research/applications/programming-examples-and-other-topics/understanding-crsp-shares-outstanding/)
that CRSP disagrees with Compustat's daily count and with TAQ in about a quarter of cases. It concluded CRSP is the one that is off.
But Compustat daily and TAQ may share a source, so their agreement proves little.
We used the companies' own quarter-end counts (`cshoq`) as the judge, for one-class companies:

| Quarter-end | CRSP within 1% | Compustat daily within 1% |
|---|---|---|
| June 2017 | 80% | 73% |
| September 2019 | 79% | 72% |
| June 2022 | 75% | 66% |
| September 2024 | 77% | 67% |

Use CRSP for one traded class on a given day. Use Compustat `cshoq` for the whole company, with untraded classes.

## Compustat around a split

If a split falls after quarter-end but before earnings, is `cshoq` in old or new terms?
Of 1,907 cases, 1,495 were in old terms, 22 in new terms, and 390 fit neither within 10%.
`insider_holdings()` checks for both.

## LSEG insider forms

Balances (`sharesheld`) are as reported: 74% jumped at a split, 5% did not, the rest traded.
Adjusted balances (`sharesheld_adj`) are smooth only 57% of the time; 19% still jump. Do not use them.

## Capital IQ

Share counts are restated to **today's** split terms, so old counts look too large. Alphabet's Class A in
2019 shows about 6 billion; it was about 300 million then. Some classes are listed twice and some are blank.
WRDS warns that corrected rows [can repeat a security](https://wrds-www.wharton.upenn.edu/pages/support/manuals-and-overviews/compustat/capital-iq/financials/wrds-overview-of-ciq-capital-structure/).
It does not mention the split restating.

## ExecuComp

[WRDS says](https://wrds-www.wharton.upenn.edu/pages/support/manuals-and-overviews/compustat/execucomp/overview-executive-compensation/) that executives'
shares are counted a couple of months after the fiscal year ends, near the proxy. `fill_insider_gaps()` allows for this.
Old counts are in old split terms. Dividing by year-end shares can be off if a split falls between.

## Effect on our functions

- **`owner_horizon()` and `adjust_13f_shares()`** use the split factor at the quarter-end. Late filings need the
  filing date's factor instead. The effect is small, about 180 positions in 20 years in our test.
- **`company_securities()`** now [undoes the splits, drops repeats and checks the total](../company-securities.md).
  Compustat's factor (`ajexq`) fit 88% of companies with splits, CRSP's 75%, one or the other 93%.

## More from WRDS

- [Shares outstanding in Compustat](https://wrds-www.wharton.upenn.edu/pages/support/support-articles/compustat/north-america/shares-outstanding-compustat/): company totals come from filings; per-class counts come from exchanges.
- [Finding splits in Compustat](https://wrds-www.wharton.upenn.edu/pages/support/support-articles/compustat/global/identifying-stock-split-occurrence/)
