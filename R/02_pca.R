# 02_pca.R
# Principal component analysis of household behaviour.
#
# Input : data/processed/households.rds
# Output: data/processed/pca.rds  (prcomp object, inputs, scores, variance table)

source(here::here("R", "00_setup.R"))

households <- readRDS(file.path(DIR_PROC, "households.rds"))

# ---- Choose and transform the inputs ---------------------------------------
# 1. Counts and dollars are right-skewed, so we take logs. Shares that pile up
#    at zero (coupons, fuel, drug/GM) get a square root.
# 2. monetary = frequency x avg_basket, so on the log scale
#    log(monetary) = log(frequency) + log(avg_basket) exactly. Putting all
#    three in the PCA would count the same information twice and produce an
#    eigenvalue of zero. We keep frequency and basket size (HOW a household
#    creates value) and leave monetary out of the inputs. Monetary is still
#    our main value measure when we profile segments.
# 3. active_weeks and n_products are dropped for the same reason: they are
#    near-copies of frequency (r = 0.94) and n_categories.
pca_inputs <- households %>%
  transmute(
    log_recency       = log(recency),
    log_frequency     = log(frequency),
    log_avg_basket    = log(avg_basket),
    log_categories    = log(n_categories),
    log_stores        = log(n_stores),
    momentum          = momentum,
    discount_rate     = discount_rate,
    coupon_trip_share = sqrt(coupon_trip_share),
    private_share     = private_share,
    fuel_share        = sqrt(fuel_share),
    fresh_share       = fresh_share,
    drug_gm_share     = sqrt(drug_gm_share)
  )

# Demonstrate the redundancy that motivated point 2 (reported in the report).
redundancy_check <- prcomp(
  pca_inputs %>% mutate(log_monetary = log(households$monetary)),
  center = TRUE, scale. = TRUE
)
smallest_eigenvalue_with_monetary <- min(redundancy_check$sdev^2)

# ---- PCA on standardized inputs --------------------------------------------
pca <- prcomp(pca_inputs, center = TRUE, scale. = TRUE)

# Sign convention: flip components so that "more" reads naturally.
#   PC1 positive = more engaged
#   PC2 positive = bigger baskets (stock-up), negative = fill-up / fuel
#   PC3 positive = discount- and fresh-oriented, negative = drug / general merchandise
flip <- c(
  PC1 = sign(pca$rotation["log_frequency", "PC1"]),
  PC2 = sign(pca$rotation["log_avg_basket", "PC2"]),
  PC3 = sign(pca$rotation["discount_rate", "PC3"])
)
for (pc in names(flip)) {
  pca$rotation[, pc] <- pca$rotation[, pc] * flip[[pc]]
  pca$x[, pc]        <- pca$x[, pc] * flip[[pc]]
}

variance <- tibble(
  component  = factor(colnames(pca$x), levels = colnames(pca$x)),
  eigenvalue = pca$sdev^2,
  prop_var   = eigenvalue / sum(eigenvalue),
  cum_var    = cumsum(prop_var)
)

loadings <- as_tibble(pca$rotation, rownames = "variable")

# Number of components carried into clustering (justified in the report):
# the scree plot bends after PC3, and PC1-PC3 are the components whose
# loadings describe a multi-variable behaviour rather than a single variable.
N_PCS <- 3

scores <- as_tibble(pca$x[, 1:6]) %>%
  mutate(household_id = households$household_id, .before = 1)

saveRDS(
  list(
    pca = pca, inputs = pca_inputs, variance = variance, loadings = loadings,
    scores = scores, n_pcs = N_PCS,
    smallest_eigenvalue_with_monetary = smallest_eigenvalue_with_monetary
  ),
  file.path(DIR_PROC, "pca.rds")
)

cat("Variance explained:\n")
print(variance %>% mutate(across(where(is.numeric), ~ round(.x, 3))), n = 12)
cat("\nLoadings (first 4 components):\n")
print(loadings %>% select(variable, PC1:PC4) %>% mutate(across(where(is.numeric), ~ round(.x, 2))), n = 12)
cat("\nSmallest eigenvalue if log(monetary) is added:", signif(smallest_eigenvalue_with_monetary, 3), "\n")
