# Known problems in the Thomson 13F data

`get_owners()` and `owner_horizon()` use Thomson's 13F data (also called S34).
`owner_breadth()` uses FactSet instead.

I read three WRDS documents on December 2, 2026: one from 2018, one from 2020, one from 2022.
Copies are in `pdfs/`. I then checked whether the problems are still in our data.

## What WRDS said, and what I found

The check compares Thomson with FactSet for five stocks: Apple, IBM, Microsoft, Exxon and
Johnson & Johnson, every quarter from 2009 to 2025. "Share found" is the middle of the five
results: the shares in Thomson as a percent of the shares in FactSet.

| Period | WRDS said | Share found now |
|---|---|---|
| 2010 Q1 and Q2 | Too few holdings | **91% and 90%: still a problem** |
| March 2011 to March 2013 | A lot of missing data | 99% to 101%: looks fixed |
| 2011 Q4 | Too many holdings | 101%: looks fixed |
| 2018 | BlackRock and a few others missing | 99%: looks fixed; BlackRock is there |
| 2019 Q3 and Q4 | A large share of holdings missing | 99%: looks fixed |

Five large stocks cannot show every gap. A smaller company could still be affected.

WRDS also found problems in Thomson's mutual fund data (S12). Our functions do not use it.

## Other low quarters

- **2010 Q1 and Q2:** BlackRock's report is missing, and so is Norges Bank's.
  `missing_owners()` lists both. `owner_horizon()` is blank for BlackRock if its five
  quarter-ends include either quarter.
- **2016 Q3, 2017 Q2 and Q3:** 95% to 96%. `missing_owners()` lists no one. I did not find the
  full cause. Norges Bank, just below the 1% cutoff, is missing in all three quarters and is part of it.

## What to do

`get_owners()`, `owner_horizon()` and `pull_tfn_first_vintage_holdings()` now warn about these
five low quarters. `owner_horizon()` warns if any of its five quarter-ends is one of them.
`options(wrds.check_owners = FALSE)` turns this off.

- Run `missing_owners()` for each quarter in your sample.
- For 2010 Q1 and Q2, use another quarter or check your result against FactSet.
- WRDS suggests its own SEC 13F data or FactSet as a substitute. Its SEC data are
  complete from June 2013.
