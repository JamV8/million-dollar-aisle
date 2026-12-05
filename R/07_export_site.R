# 07_export_site.R
# Export everything the presentation website shows as JSON.
#
# The website never computes a statistic of its own and never has a number
# typed into it by hand: every figure on screen is read from these two files.
#
# Input : all data/processed/*.rds
# Output: docs/data/households.json  (one entry per household, as parallel arrays)
#         docs/data/summary.json     (segment tables, model results, budget results)

source(here::here("R", "00_setup.R"))
library(jsonlite)

pca_out <- readRDS(file.path(DIR_PROC, "pca.rds"))
km_out  <- readRDS(file.path(DIR_PROC, "kmeans.rds"))
seg_out <- readRDS(file.path(DIR_PROC, "segments.rds"))
log_out <- readRDS(file.path(DIR_PROC, "logistic.rds"))
bud     <- readRDS(file.path(DIR_PROC, "budget.rds"))

DIR_SITE <- here("docs", "data")
dir.create(DIR_SITE, recursive = TRUE, showWarnings = FALSE)
SEGMENTS <- seg_out$levels

# ---- One entry per household ------------------------------------------------
hh <- seg_out$households %>%
  left_join(log_out$scores, by = "household_id") %>%
  left_join(bud$households %>% select(household_id, at_risk, headroom), by = "household_id")

households <- list(
  pc1 = round(hh$PC1, 3), pc2 = round(hh$PC2, 3), pc3 = round(hh$PC3, 3),
  cluster   = hh$cluster,
  segment   = as.integer(hh$segment) - 1L,          # index into summary.segments
  spend     = round(hh$monetary),                    # dollars, Jan-Sep
  trips     = hh$frequency,
  recency   = hh$recency,
  basket    = round(hh$avg_basket, 1),
  momentum  = round(hh$momentum, 2),
  p_return  = round(hh$p_return, 5),
  returned  = hh$retained,
  faded     = as.integer(hh$faded),
  holdout_spend = round(hh$holdout_spend),           # dollars, Oct-Dec
  at_risk   = round(hh$at_risk, 1),
  headroom  = round(hh$headroom, 1)
)
write_json(households, file.path(DIR_SITE, "households.json"), auto_unbox = TRUE, digits = NA)

# ---- Summary tables ---------------------------------------------------------
rows <- function(d) d %>% mutate(across(where(is.factor), as.character))
prof <- seg_out$segment_profile

summary_out <- list(
  design = list(
    households = nrow(hh), returned = sum(hh$retained), not_returned = sum(hh$retained == 0),
    return_rate = mean(hh$retained),
    sales_share_of_non_returners = sum(hh$monetary[hh$retained == 0]) / sum(hh$monetary),
    feature_period = c("2017-01-01", "2017-09-30"), holdout_period = c("2017-10-01", "2017-12-31"),
    with_demographics = sum(hh$has_demographics),
    transaction_rows = nrow(load_transactions()),
    test_weeks = 12
  ),
  segments = rows(prof %>% mutate(annual_spend = monetary_mean * 12 / 9, colour = unname(SEGMENT_COLORS[as.character(segment)]))),
  monthly  = rows(seg_out$monthly %>% select(segment, month, spend_per_household, period)),
  months   = month.abb,
  slipping_rule = list(momentum_ratio = exp(seg_out$rule$momentum_cut), recency_days = seg_out$rule$recency_cut),
  crosswalk = rows(seg_out$crosswalk),
  pca = list(
    variance = rows(pca_out$variance),
    loadings = rows(pca_out$loadings %>% select(variable, PC1, PC2, PC3)),
    smallest_eigenvalue_with_monetary = pca_out$smallest_eigenvalue_with_monetary
  ),
  kmeans = list(k_final = km_out$k_final, diagnostics = rows(km_out$diagnostics),
                centers = unname(split(round(km_out$centers, 3), row(km_out$centers)))),
  logistic = list(
    auc_test = log_out$auc_test, auc_ci = unname(log_out$auc_ci[c(1, 3)]),
    brier_test = log_out$brier_test, brier_null = log_out$brier_null,
    cutoff = log_out$cutoff_youden,
    coefficients = rows(log_out$coefs %>% select(term, estimate, std.error, p.value, odds_ratio, std_estimate)),
    roc = rows(log_out$roc %>% filter(is.finite(threshold)) %>% mutate(across(everything(), ~ round(.x, 4)))),
    calibration = rows(log_out$calibration),
    cutoffs = rows(log_out$cutoff_table),
    cv = rows(log_out$cv_summary),
    by_segment = rows(log_out$by_segment)
  ),
  budget = list(
    settings = bud$settings,
    ranges = rows(bud$ranges),
    segment_inputs = rows(bud$seg_inputs),
    recommended = rows(bud$recommended),
    strategies = rows(bud$named_score),
    winner_shares = rows(bud$winner_shares),
    sensitivity = rows(bud$sensitivity),
    campaign_did = rows(bud$campaign_did),
    test_design = rows(bud$test_design),
    # a random 4,000 of the 53,130 splits, for the cloud of dots: columns are the six
    # segment shares (in SEGMENTS order), then average efficiency and worst-10% efficiency
    cloud = unname(split(round(as.matrix(bud$grid_cloud %>% select(all_of(SEGMENTS), efficiency, p10_efficiency)), 3),
                         seq_len(nrow(bud$grid_cloud))))
  )
)
write_json(summary_out, file.path(DIR_SITE, "summary.json"), auto_unbox = TRUE, digits = 6, dataframe = "rows", na = "null")

cat("Wrote:\n")
for (f in list.files(DIR_SITE, full.names = TRUE)) cat(sprintf("  %-28s %6.0f KB\n", basename(f), file.size(f) / 1024))
