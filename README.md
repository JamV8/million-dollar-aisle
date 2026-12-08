# The Million-Dollar Aisle

*Dzhamal Chapanov · MATH 167R, Project 3 · Fall 2026*

**A grocery retailer has $1,000,000 for marketing. I followed 2,446 real households for a year to work out what kinds of customers it has, which of them come back, and how the money should be split.**

**[Presentation website](https://jamv8.github.io/million-dollar-aisle/)** · **[Full report](https://jamv8.github.io/million-dollar-aisle/report.html)** (rendered from `report/report.qmd`)

## What I found

**Six kinds of shopper.** PCA on twelve shopping behaviours and k-means clustering give five groups; one business rule splits out a sixth, the high-value households whose spending is already falling.

| Segment | Households | Share of sales | Annual spend | Came back Oct to Dec |
|---|---:|---:|---:|---:|
| Everyday Regulars | 497 | 34.4% | $3,133 | 99.4% |
| Stock-Up Households | 551 | 37.6% | $3,093 | 99.3% |
| Slipping High-Spenders | 219 | 10.5% | $2,182 | 95.0% |
| Deal-Driven Occasionals | 603 | 13.6% | $1,021 | 96.4% |
| Quick-Stop Shoppers | 366 | 3.4% | $423 | 88.8% |
| Nearly Gone | 210 | 0.5% | $108 | 71.4% |

**Almost everyone comes back, and that is not the problem.** 94.2% of households shopped again in the last three months of the year. A logistic regression ranks who will (test AUC 0.869). But the 141 households that left made up only 1.26% of sales. The bigger loss is households that stay and spend less: the Slipping High-Spenders went from $238 a month in January to $78 in September.

**The budget.** Nobody knows how each segment responds to marketing, because the retailer never ran a randomized test, and its past campaigns went to its best customers. So I did not argue for one split. I scored 53,130 different splits under 1,000 different sets of assumptions about how customers respond, and took the one that does best on average:

| Segment | Allocation | Per contacted household |
|---|---:|---:|
| Everyday Regulars | $230,000 | $5.14 |
| Stock-Up Households | $230,000 | $4.64 |
| Slipping High-Spenders | $150,000 | $7.61 |
| Deal-Driven Occasionals | $260,000 | $4.79 |
| Quick-Stop Shoppers | $90,000 | $2.73 |
| Nearly Gone | $40,000 | $2.12 |

Spending on the households most likely to return, or least likely to return, or the way the retailer targeted its past campaigns, all do clearly worse. Whether the $1,000,000 pays for itself cannot be known from this data, so every segment keeps a 10% no-contact control group and the result is measured.

## How to reproduce

You need R (4.3 or newer) and Quarto.

```r
install.packages(c("completejourney", "tidyverse", "here", "rsample", "yardstick",
                   "broom", "pROC", "car", "cluster", "fpc", "patchwork", "ggrepel",
                   "knitr", "rmarkdown"))
```

Then, from the project root:

```sh
Rscript R/01_build_features.R   # downloads the full transactions once (about 13 MB), builds one row per household
Rscript R/02_pca.R
Rscript R/03_kmeans.R           # about half a minute (bootstrap stability)
Rscript R/04_segments.R
Rscript R/05_logistic.R
Rscript R/06_budget.R           # under a minute (53,130 splits x 1,000 scenarios)
Rscript R/07_export_site.R      # writes the two JSON files the website reads
quarto render report/report.qmd
cp report/report.html docs/report.html
```

To look at the website locally, serve the `docs/` folder (for example `python3 -m http.server --directory docs`) and open the address it prints.

Each script reads the output of the one before it from `data/processed/` and writes its own. Those outputs are committed, so the report can be rendered without rerunning anything. All random steps use one seed (`SEED <- 167` in `R/00_setup.R`).

**Why the full data.** The assignment's starter code uses `transactions_sample`, a random 5% of purchase rows. In a 5% sample most households show no purchase in a given three months only because their rows were not drawn, so "did not return" would measure the sampling and not the customer. This project uses the full 1.47 million rows from `get_transactions()` in the same package.

## How the repository is organized

```
R/
  00_setup.R            constants, paths, colours, cached data loader (sourced by every script)
  01_build_features.R   1.47M purchase rows -> one row per household (22 behaviours + outcome)
  02_pca.R              PCA on 12 standardized behaviours
  03_kmeans.R           k-means on PC1 to PC3, diagnostics for k = 2..8
  04_segments.R         five clusters -> six named business segments
  05_logistic.R         logistic regression for returning in Oct to Dec
  06_budget.R           budget simulation, break-even, test design
  07_export_site.R      everything the website shows, exported as JSON
data/
  processed/            outputs of the scripts (.rds), committed
  raw/                  cached download, git-ignored, recreated by script 01
report/
  report.qmd            the report; reads data/processed, shows every script folded
  report.html           rendered report
docs/                   the presentation website, served by GitHub Pages
  index.html, style.css, app.js   one scroll-driven page; 2,446 dots, one per household
  data/                 households.json and summary.json, written by script 07
  report.html           copy of the rendered report
output/figures/         standalone figures
site/prototypes/        six early visual directions for the website
project_3_customer_segmentation_retention.qmd   the assignment brief
```

**Git.** Work is committed in small steps, one per analysis stage, on a single branch. Data that can be regenerated (`data/raw/`) is ignored; data that the report needs (`data/processed/`) is tracked so the report renders on a fresh clone.

## The website

The page in `docs/` tells the same story as the report for someone who will not read the report. Each dot is one household, and the dots regroup into a new chart in every section: the PCA cloud, households against sales, monthly spend, the return model, the 53,130 budget splits, the recommended split with buttons to compare it against simpler rules, and the test with its control group. Pointing at a dot shows the household (or the budget split) behind it.

One section is a small simulator: three sliders set the assumptions the result depends on most, and the page recomputes the extra sales, the profit or loss, and the best split for that one case. It uses the same response formula as `R/06_budget.R`, rewritten in JavaScript, with the segment inputs from the exported data.

The page has no numbers typed into it. Every figure on screen is read from the two JSON files that `R/07_export_site.R` writes from the analysis output, or computed from them by that formula.

## Data

dunnhumby "The Complete Journey", through the [`completejourney`](https://github.com/bradleyboehmke/completejourney) R package: 2,469 households, one year of purchases, with product, coupon, campaign and partial demographic tables. Features use January 1 to September 30, 2017; the outcome is whether the household purchased from October 1 to December 31.
