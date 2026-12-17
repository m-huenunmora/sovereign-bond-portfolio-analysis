# When France and Germany Reprice

**Estimated Impact on a Euro Sovereigns Portfolio Through Scenario Analysis**

Independent fixed-income analysis of German and French sovereign yield shocks and their estimated valuation impact on the iShares Core € Govt Bond UCITS ETF. The analysis applies historical yield changes and hypothetical joint stresses to the ETF's holdings as of 27 November 2026, using maturity-specific yield shocks and DV01-based valuation.

## Project files

- [Full financial research report (PDF)](When%20France%20and%20Germany%20Reprice.pdf) — economic context, scenario design, valuation results and portfolio implications.
- [Executive summary (PDF)](Executive_Summary.pdf) — automated executive summary and supplementary numerical results, including extended NAV comparisons and historical stress screening.
- [Main analysis (R)](Sovereign_Bond_Analysis.R) — data import, validation, portfolio exposures, scenario calculations and visualization.
- [Historical stress screening (R)](Historical_Stress_Screening.R) — extreme yield movements across maturities and horizons, and estimated portfolio losses across selected historical windows.
- [Executive summary (R Markdown)](Executive_Summary.Rmd) — reporting from saved analytical outputs.

## Methodology

- Constant-maturity German (ZAR) and French (TEC) yield series at 2, 5, 10, 15 and 25 years.
- Historical screening for the largest yield increases over rolling horizons of 1, 5, 20 and 40 trading days.
- Historical yield-curve shocks and hypothetical joint stress scenarios.
- First-order duration-based valuation using DV01, with holdings mapped to maturity buckets.
- Country-level valuation contributions, loss concentration and historical NAV comparisons.

All other portfolio exposures are held unchanged. The NAV comparison is not an attribution of actual historical returns. The exploratory portfolio rankings compare selected historical windows.

## Data sources and inputs

Reproducing the calculations from raw inputs requires eleven files:

| Source | Input |
| --- | --- |
| BlackRock / iShares | One Excel workbook for the iShares Core € Govt Bond UCITS ETF with holdings as of 27 November 2026 and historical NAVs (`Holdings` and `Historical NAVs` worksheets). |
| Deutsche Bundesbank | Five CSV exports (ZAR series, 2Y, 5Y, 10Y, 15Y, 25Y). |
| Banque de France | Five CSV exports (TEC series, 2Y, 5Y, 10Y, 15Y, 25Y). |

### BlackRock / iShares — ETF holdings and historical NAVs

[Official ETF product page](https://www.ishares.com/de/privatanleger/de/produkte/251740/ishares-core-govt-bond-ucits-etf)

- Fund: iShares Core € Govt Bond UCITS ETF (EUR Distributing)
- ISIN: `IE00B4WXJJ64`
- Reference holdings date: 27 November 2026
- File: Excel workbook (.xlsx), including `Holdings` and `Historical NAVs` worksheets.

### Deutsche Bundesbank — German sovereign yields

[Data catalogue: Daily term structure on listed Federal securities](https://www.bundesbank.de/en/statistics/money-and-capital-markets/interest-rates-and-yields/daily-term-structure-on-listed-federal-securities-651570)

Daily yields derived from the term structure for Federal securities with annual coupon payments (ZAR series). Download the following five series as CSV files.

| Maturity | Series identifier |
| --- | --- |
| 2Y | `BBSIS.D.I.ZAR.ZI.EUR.S1311.B.A604.R02XX.R.A.A._Z._Z.A` |
| 5Y | `BBSIS.D.I.ZAR.ZI.EUR.S1311.B.A604.R05XX.R.A.A._Z._Z.A` |
| 10Y | `BBSIS.D.I.ZAR.ZI.EUR.S1311.B.A604.R10XX.R.A.A._Z._Z.A` |
| 15Y | `BBSIS.D.I.ZAR.ZI.EUR.S1311.B.A604.R15XX.R.A.A._Z._Z.A` |
| 25Y | `BBSIS.D.I.ZAR.ZI.EUR.S1311.B.A604.R25XX.R.A.A._Z._Z.A` |

### Banque de France — French sovereign yields

[Webstat: Financial Market Data catalogue (English)](https://webstat.banque-france.fr/en/catalog/fm/)

Daily constant-maturity sovereign yields (TEC series). Download the following five series as CSV files.

| Maturity | Series identifier | Official series page |
| --- | --- | --- |
| 2Y | `FM.D.FR.EUR.FR2.BB.FRMOYTEC2.HSTA` | [TEC 2Y](https://webstat.banque-france.fr/en/catalog/fm/FM.D.FR.EUR.FR2.BB.FRMOYTEC2.HSTA) |
| 5Y | `FM.D.FR.EUR.FR2.BB.FRMOYTEC5.HSTA` | [TEC 5Y](https://webstat.banque-france.fr/en/catalog/fm/FM.D.FR.EUR.FR2.BB.FRMOYTEC5.HSTA) |
| 10Y | `FM.D.FR.EUR.FR2.BB.FRMOYTEC10.HSTA` | [TEC 10Y](https://webstat.banque-france.fr/en/catalog/fm/FM.D.FR.EUR.FR2.BB.FRMOYTEC10.HSTA) |
| 15Y | `FM.D.FR.EUR.FR2.BB.FRMOYTEC15.HSTA` | [TEC 15Y](https://webstat.banque-france.fr/en/catalog/fm/FM.D.FR.EUR.FR2.BB.FRMOYTEC15.HSTA) |
| 25Y | `FM.D.FR.EUR.FR2.BB.FRMOYTEC25.HSTA` | [TEC 25Y](https://webstat.banque-france.fr/en/catalog/fm/FM.D.FR.EUR.FR2.BB.FRMOYTEC25.HSTA) |

The historical screening starts on 1 January 2024. The yield data should cover at least 1 January 2024 through 22 October 2026, and the exact original observation coverage is required to reproduce the screening rankings.

The R script checks the exact yield-series identifiers and reconciles reference country weights. Use the same holdings snapshot and historical series coverage as the original analysis. A current holdings download is not a substitute for the historical snapshot. Consult the original providers for access and permitted use of raw data.

## Run the analysis

Open RStudio and set the working directory to the folder containing the project files. Required R packages: `readxl`, `ggplot2`, `flextable`, `rmarkdown` and `knitr`. PDF rendering also requires a LaTeX distribution with XeLaTeX (e.g. TinyTeX). Times New Roman is used in the original chart styling.

```r
# Run in the same R session, from the project directory.
source("Sovereign_Bond_Analysis.R")
source("Historical_Stress_Screening.R")
rmarkdown::render("Executive_Summary.Rmd")
```

The main script prompts for the iShares workbook first, then the five German CSVs and the five French CSVs, in the maturity order given above. The screening script depends on objects created in the main script through Part VI.a; it does not depend on the final valuation or graph calculations.

## Generated report inputs

The main script saves `report_results.rds`, and the screening script saves `stress_screening_results.rds`. With these two files available in the project directory, the executive summary can be rendered again without selecting the original data files:

```r
rmarkdown::render("Executive_Summary.Rmd")
```

The main script also generates the valuation and yield-curve charts and an editable Word table. These are not required to render the executive summary.

## AI acknowledgment

AI assistance was used for writing, refining, and documenting the R code, as well as setting up automated reporting. All conceptual work, scenario selection, financial interpretation, and conclusions are solely the author's.
