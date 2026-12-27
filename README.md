# Orange juice pricing under wholesale inflation

A retail pricing study using [Dominick’s scanner panel in bayesm](https://rdrr.io/cran/bayesm/man/orangeJuice.html). The 106,139 rows cover 11 brand–pack combinations, 83 stores and 121 weeks. The project estimates a demand system and prices the basket jointly.

## Decision at a 10% cost shock

| Plan | Revenue | 64 oz units | Gross margin | Rate |
|---|---:|---:|---:|---:|
| Pre-shock | $3,301 | 1,620 | $1,320 | 40.0% |
| Hold prices | $3,301 | 1,620 | $1,122 | 34.0% |
| Flat +10% | $3,232 | 1,443 | $1,293 | 40.0% |
| Joint optimum | $3,298 | 1,429 | $1,379 | 41.8% |
| Volume-protected pilot | $3,298 | 1,539 | $1,230 | 37.3% |

Figures are modeled per average store-week. Test roughly +5.76% on nine products while holding Minute Maid 96 oz and Tree Fresh 64 oz. The joint optimum raises the same nine by 15% but sacrifices 11.8% of volume. Treat results as hypotheses for a controlled store test.

## Run locally

Use R 4.3 or later and the [Quarto CLI](https://quarto.org/docs/get-started/). From the repository root, install the packages once in R.

```r
install.packages(c("bayesm", "dplyr", "tidyr", "ggplot2", "fixest",
                   "scales", "shiny", "bslib", "plotly", "knitr", "rmarkdown"))
```

Run each command from the project root in a terminal. The app and report each rebuild the analysis directly.

```sh
Rscript scripts/03_price_optimization.R
quarto render report.qmd
Rscript -e 'shiny::runApp("app", launch.browser = TRUE)'
```

The first command writes model summaries, 121 elasticities with store-clustered intervals, scenario totals and product detail to outputs/. The report renders to report.html. Both destinations are ignored by Git. Run scripts/01_data_prep.R separately for the descriptive summary and seasonal plot.

## Design

- **Panel.** The tidyverse pipeline treats prices as dollars per ounce and exp(logmove) as ounces, consistent with pack multiples. Dividing volume by 64 and multiplying prices by 64 preserves revenue. Volume-weighted prices reproduce observed mean sales dollars. Pack prices use the original size.
- **Demand.** fixest estimates pooled and brand-specific own slopes with brand, store and week effects. Eleven separate equations then include all prices and promotion controls with within-week variation. Rows of E identify demand and columns identify price. Positive off-diagonals indicate potential substitution. Negative entries are retained. The app filters demand rows while keeping category totals intact.
- **Pricing.** Q = Q0 × exp(E log(P/P0)) with elementwise ratios. Four starting points feed a bounded L-BFGS-B search in log price ratios. Prices cannot fall or exceed the smaller of +15% and the historical product-level 95th percentile. Local convergence does not guarantee a global optimum.
- **Scenarios.** Unit cost starts at 60% of baseline price. Flat pass-through matches the percentage cost shock, preserving the margin rate. Exact dollar recovery per unit would require +6% at a 10% shock. The pilot scales the optimized log changes to retain at least 95% of category and 90% of individual volumes. It is a sensitivity scenario. Custom and flat moves can exceed the optimizer bounds.
- **Limits.** Demand is observational. Promotions, stockouts and anticipated demand can bias slopes. The historical sample, assumed costs and constant elasticities limit extrapolation. Gross margin excludes overhead. Verify switching and volume with matched control stores before rollout.

Tested with R 4.5.0, bayesm 3.1-6, fixest 0.14.2 and Quarto 1.7.32.
