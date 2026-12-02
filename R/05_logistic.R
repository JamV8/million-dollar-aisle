# 05_logistic.R
# Logistic regression: probability that a household returns in the holdout.
#
# Question: given what we know on Sep 30, what is the probability that this
# household makes at least one purchase between Oct 1 and Dec 31?
#
# Input : segments.rds (household table with clusters, segments, PC scores)
# Output: data/processed/logistic.rds

source(here::here("R", "00_setup.R"))
suppressPackageStartupMessages({
  library(rsample)     # tidymodels: train/test split and cross-validation
  library(yardstick)   # tidymodels: metrics
  library(broom)       # tidymodels: tidy model output
  library(pROC)        # ROC curve with confidence interval
  library(car)         # variance inflation factors
})

seg_out <- readRDS(file.path(DIR_PROC, "segments.rds"))
pca_out <- readRDS(file.path(DIR_PROC, "pca.rds"))

# Modelling table: the same twelve transformed behaviours used in the PCA.
dat <- bind_cols(
  seg_out$households %>% select(household_id, retained, cluster, segment),
  pca_out$inputs
) %>%
  mutate(cluster = factor(cluster))

BEHAVIOURS <- names(pca_out$inputs)

# ---- Train / test split -----------------------------------------------------
# 75 / 25, stratified so both sets keep the 5.8% non-return rate.
set.seed(SEED)
split <- initial_split(dat, prop = 0.75, strata = retained)
train <- training(split)
test  <- testing(split)

# ---- Helpers that never let test data leak into training --------------------
# PCA and k-means are refit on the training rows only; the test rows are then
# projected onto those components and assigned to the nearest training centroid.
add_pcs_and_clusters <- function(fit_rows, new_rows, n_pcs = 3, k = 5) {
  p <- prcomp(fit_rows[BEHAVIOURS], center = TRUE, scale. = TRUE)
  score <- function(d) as_tibble(predict(p, d[BEHAVIOURS])[, 1:6]) %>% set_names(paste0("pc", 1:6))
  z_fit <- score(fit_rows); z_new <- score(new_rows)
  km <- kmeans(z_fit[, 1:n_pcs], centers = k, nstart = 25, iter.max = 100, algorithm = "Lloyd")
  nearest <- function(z) {
    d <- sapply(seq_len(k), function(j) rowSums(sweep(as.matrix(z[, 1:n_pcs]), 2, km$centers[j, ])^2))
    factor(max.col(-d), levels = seq_len(k))
  }
  list(
    fit = bind_cols(fit_rows, z_fit, km_cluster = factor(km$cluster, levels = seq_len(k))),
    new = bind_cols(new_rows, z_new, km_cluster = nearest(z_new))
  )
}

# ---- Candidate models -------------------------------------------------------
formulas <- list(
  "Recency only"            = retained ~ log_recency,
  "RFM"                     = retained ~ log_recency + log_frequency + log_avg_basket,
  "Behaviour (12 inputs)"   = reformulate(BEHAVIOURS, "retained"),
  "PC scores (PC1-PC3)"     = retained ~ pc1 + pc2 + pc3,
  "PC scores (PC1-PC6)"     = retained ~ pc1 + pc2 + pc3 + pc4 + pc5 + pc6,
  "RFM + clusters"          = retained ~ log_recency + log_frequency + log_avg_basket + km_cluster,
  "Behaviour + clusters"    = reformulate(c(BEHAVIOURS, "km_cluster"), "retained")
)

fit_glm <- function(f, d) suppressWarnings(glm(f, family = binomial, data = d))
auc_of  <- function(truth, prob) as.numeric(pROC::auc(truth, prob, quiet = TRUE, direction = "<"))

# ---- Compare models with repeated cross-validation on the TRAINING set ------
set.seed(SEED)
folds <- vfold_cv(train, v = 10, repeats = 5, strata = retained)

cv_results <- map_dfr(seq_len(nrow(folds)), function(i) {
  parts <- add_pcs_and_clusters(analysis(folds$splits[[i]]), assessment(folds$splits[[i]]))
  map_dfr(names(formulas), function(m) {
    fit  <- fit_glm(formulas[[m]], parts$fit)
    prob <- suppressWarnings(predict(fit, parts$new, type = "response"))
    tibble(model = m, fold = i,
           auc = auc_of(parts$new$retained, prob),
           brier = mean((prob - parts$new$retained)^2))
  })
})

cv_summary <- cv_results %>%
  group_by(model) %>%
  summarise(cv_auc = mean(auc), cv_auc_sd = sd(auc), cv_brier = mean(brier), .groups = "drop") %>%
  mutate(model = factor(model, levels = names(formulas))) %>%
  arrange(model)

# ---- Multicollinearity (Part 6.3) -------------------------------------------
tr <- add_pcs_and_clusters(train, test)
train_x <- tr$fit; test_x <- tr$new

vif_tbl <- function(fit, label) {
  v <- car::vif(fit)
  if (is.matrix(v)) v <- v[, "GVIF^(1/(2*Df))"]^2     # comparable scale for factors
  tibble(model = label, term = names(v), vif = as.numeric(v))
}
vif_table <- bind_rows(
  vif_tbl(fit_glm(formulas[["Behaviour (12 inputs)"]], train_x), "Behaviour (12 inputs)"),
  vif_tbl(fit_glm(formulas[["PC scores (PC1-PC6)"]],  train_x), "PC scores (PC1-PC6)"),
  vif_tbl(fit_glm(formulas[["Behaviour + clusters"]], train_x), "Behaviour + clusters"),
  vif_tbl(fit_glm(formulas[["RFM + clusters"]],       train_x), "RFM + clusters")
)

# Adding ALL twelve PC scores to the twelve behaviours is an exact linear
# dependence: the PCs are weighted sums of those same variables.
p12 <- prcomp(train[BEHAVIOURS], center = TRUE, scale. = TRUE)
alias_fit <- fit_glm(
  reformulate(c(BEHAVIOURS, paste0("PC", 1:12)), "retained"),
  bind_cols(train, as_tibble(p12$x))
)
n_aliased <- sum(is.na(coef(alias_fit)))

# ---- Final model ------------------------------------------------------------
# All the richer models are statistically tied (cross-validated AUC 0.88-0.89,
# fold-to-fold SD about 0.05). We keep the 12-behaviour model because its
# coefficients are directly interpretable. Swapping the behaviours for PC
# scores removes the multicollinearity but does not predict better, and adding
# clusters on top of the behaviours adds nothing (see cv_summary).
FINAL <- "Behaviour (12 inputs)"
final_fit <- fit_glm(formulas[[FINAL]], train_x)

coefs <- tidy(final_fit, conf.int = TRUE) %>%
  mutate(odds_ratio = exp(estimate), or_low = exp(conf.low), or_high = exp(conf.high))

# Standardized coefficients (per 1 SD) to compare strength across predictors
sds <- sapply(train_x[BEHAVIOURS], sd)
coefs <- coefs %>% mutate(std_estimate = estimate * c(NA, sds[term[-1]]))

test_pred <- test_x %>%
  mutate(p_return = predict(final_fit, test_x, type = "response"))

roc_test <- pROC::roc(test_pred$retained, test_pred$p_return, quiet = TRUE, direction = "<")
auc_ci   <- as.numeric(pROC::ci.auc(roc_test, method = "bootstrap", boot.n = 2000))

# ---- Cutoffs ----------------------------------------------------------------
# The event the business cares about is NOT returning, so we describe a cutoff
# as "flag the household as at-risk when P(return) < cutoff".
#   sensitivity = share of true returners predicted to return
#   specificity = share of true non-returners that we flag
metrics_at <- function(d, cutoff) {
  pred_return <- d$p_return >= cutoff
  tp <- sum(pred_return & d$retained == 1); fn <- sum(!pred_return & d$retained == 1)
  tn <- sum(!pred_return & d$retained == 0); fp <- sum(pred_return & d$retained == 0)
  tibble(
    cutoff = cutoff, tp = tp, fp = fp, fn = fn, tn = tn,
    accuracy = (tp + tn) / nrow(d),
    sensitivity = tp / (tp + fn),
    specificity = tn / (tn + fp),
    precision_return = tp / (tp + fp),               # PPV: predicted returners who return
    precision_at_risk = if (tn + fn > 0) tn / (tn + fn) else NA_real_,  # flagged who really leave
    flagged = tn + fn
  )
}

# Choose the cutoff on TRAINING data (out-of-fold predictions), then apply to test.
set.seed(SEED)
oof_folds <- vfold_cv(train, v = 10, strata = retained)
train_oof <- map_dfr(oof_folds$splits, function(s) {
  fit <- fit_glm(formulas[[FINAL]], analysis(s))
  assessment(s) %>% mutate(p_return = predict(fit, assessment(s), type = "response"))
})
grid <- seq(0.50, 0.99, by = 0.005)
train_curve <- map_dfr(grid, ~ metrics_at(train_oof, .x)) %>% mutate(youden = sensitivity + specificity - 1)
CUTOFF_YOUDEN <- train_curve$cutoff[which.max(train_curve$youden)]

cutoff_table <- map_dfr(c(0.5, CUTOFF_YOUDEN), ~ metrics_at(test_pred, .x))
test_curve   <- map_dfr(grid, ~ metrics_at(test_pred, .x))

# ---- Calibration on the test set --------------------------------------------
calibration <- test_pred %>%
  mutate(bin = ntile(p_return, 8)) %>%
  group_by(bin) %>%
  summarise(n = n(), mean_predicted = mean(p_return), observed = mean(retained), .groups = "drop") %>%
  mutate(se = sqrt(observed * (1 - observed) / n))
brier_test <- mean((test_pred$p_return - test_pred$retained)^2)
brier_null <- mean((mean(train$retained) - test_pred$retained)^2)

# ---- Out-of-fold scores for EVERY household ---------------------------------
# Used for the by-segment check and for the budget. Each household is scored by
# a model that never saw it.
set.seed(SEED)
all_folds <- vfold_cv(dat, v = 10, strata = retained)
scores <- map_dfr(all_folds$splits, function(s) {
  fit <- fit_glm(formulas[[FINAL]], analysis(s))
  assessment(s) %>% transmute(household_id, p_return = predict(fit, assessment(s), type = "response"))
})

by_segment <- dat %>%
  left_join(scores, by = "household_id") %>%
  group_by(segment) %>%
  summarise(
    households = n(),
    not_returned = sum(retained == 0),
    observed_return = mean(retained),
    predicted_return = mean(p_return),
    auc = if (n_distinct(retained) == 2 && sum(retained == 0) >= 5) auc_of(retained, p_return) else NA_real_,
    brier = mean((p_return - retained)^2),
    flagged_at_youden = mean(p_return < CUTOFF_YOUDEN),
    .groups = "drop"
  )
overall_oof_auc <- auc_of(dat$retained, scores$p_return[match(dat$household_id, scores$household_id)])

saveRDS(
  list(
    split_sizes = c(train = nrow(train), test = nrow(test),
                    train_nonreturn = sum(train$retained == 0), test_nonreturn = sum(test$retained == 0)),
    cv_summary = cv_summary, cv_results = cv_results,
    vif_table = vif_table, n_aliased = n_aliased,
    final_name = FINAL, final_fit = final_fit, coefs = coefs,
    test_pred = test_pred %>% select(household_id, retained, segment, p_return),
    roc = tibble(threshold = roc_test$thresholds, sensitivity = roc_test$sensitivities, specificity = roc_test$specificities),
    auc_test = as.numeric(roc_test$auc), auc_ci = auc_ci,
    cutoff_youden = CUTOFF_YOUDEN, cutoff_table = cutoff_table, test_curve = test_curve, train_curve = train_curve,
    calibration = calibration, brier_test = brier_test, brier_null = brier_null,
    scores = scores, by_segment = by_segment, overall_oof_auc = overall_oof_auc
  ),
  file.path(DIR_PROC, "logistic.rds")
)

show <- function(x) x %>% mutate(across(where(is.double), ~ signif(.x, 3))) %>% as.data.frame() %>% print()
cat("Split:\n"); print(c(train = nrow(train), test = nrow(test), train_non = sum(train$retained == 0), test_non = sum(test$retained == 0)))
cat("\n== CV comparison (training set, 10-fold x 5) ==\n"); show(cv_summary)
cat("\n== VIF ==\n"); show(vif_table)
cat("\nAliased coefficients when all 12 PCs are added:", n_aliased, "\n")
cat("\n== Final model coefficients ==\n"); show(coefs %>% select(term, estimate, std.error, p.value, odds_ratio, std_estimate))
cat(sprintf("\nTest AUC %.3f (95%% CI %.3f-%.3f) | Brier %.4f vs null %.4f | Youden cutoff %.3f\n",
            as.numeric(roc_test$auc), auc_ci[1], auc_ci[3], brier_test, brier_null, CUTOFF_YOUDEN))
cat("\n== Test metrics at cutoffs ==\n"); show(cutoff_table)
cat("\n== Calibration ==\n"); show(calibration)
cat("\n== By segment (out-of-fold, all households) ==\n"); show(by_segment)
cat("Overall out-of-fold AUC:", round(overall_oof_auc, 3), "\n")
