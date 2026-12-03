# 04_segments.R
# From five k-means clusters to six business segments.
#
# K-means groups households by how similar they are. It knows nothing about
# what the business can DO with a group. Two things change between the
# clusters and the segments:
#
#   1. Names. Each cluster gets a label that describes its evidence.
#   2. One business rule. Inside the two high-value clusters we pull out the
#      households whose spending is clearly slowing down. K-means cannot find
#      them: "momentum" is only one of twelve inputs and loads on PC4, which
#      is not used for clustering. But for the budget they are the single most
#      important group, because they have the most revenue to lose.
#
# Input : households.rds, pca.rds, kmeans.rds, raw transactions (monthly table)
# Output: data/processed/segments.rds (household-level labels + profile tables)

source(here::here("R", "00_setup.R"))

households <- readRDS(file.path(DIR_PROC, "households.rds"))
pca_out    <- readRDS(file.path(DIR_PROC, "pca.rds"))
km_out     <- readRDS(file.path(DIR_PROC, "kmeans.rds"))

# ---- The "slipping" rule ----------------------------------------------------
# A high-value household is flagged when, using feature-period data only,
#   (a) its Jul-Sep monthly spend fell to 60% or less of its Jan-Jun monthly
#       spend (momentum <= log(0.6)), OR
#   (b) it has not shopped for more than 21 days (its cluster's median is 3).
MOMENTUM_CUT <- log(0.6)
RECENCY_CUT  <- 21

SEGMENT_LEVELS <- c(
  "Everyday Regulars", "Stock-Up Households", "Slipping High-Spenders",
  "Deal-Driven Occasionals", "Quick-Stop Shoppers", "Nearly Gone"
)

seg <- households %>%
  left_join(km_out$assignments, by = "household_id") %>%
  left_join(pca_out$scores, by = "household_id") %>%
  mutate(
    slipping = cluster %in% c(1, 2) & (momentum <= MOMENTUM_CUT | recency > RECENCY_CUT),
    segment = case_when(
      slipping     ~ "Slipping High-Spenders",
      cluster == 1 ~ "Everyday Regulars",
      cluster == 2 ~ "Stock-Up Households",
      cluster == 3 ~ "Deal-Driven Occasionals",
      cluster == 4 ~ "Quick-Stop Shoppers",
      cluster == 5 ~ "Nearly Gone"
    ),
    segment = factor(segment, levels = SEGMENT_LEVELS),
    # Holdout-period facts used ONLY to validate the segments afterwards
    feature_monthly = monetary / 9,
    holdout_monthly = holdout_spend / 3,
    spend_ratio     = (holdout_monthly + 5) / (feature_monthly + 5),
    faded           = retained == 1 & spend_ratio < 0.5    # came back, but at under half the run-rate
  )

profile <- function(data, by) {
  data %>%
    group_by({{ by }}) %>%
    summarise(
      households        = n(),
      pct_households    = n() / nrow(data),
      sales_share       = sum(monetary) / sum(data$monetary),
      recency_med       = median(recency),
      frequency_med     = median(frequency),
      monetary_med      = median(monetary),
      monetary_mean     = mean(monetary),
      avg_basket_med    = median(avg_basket),
      categories_med    = median(n_categories),
      momentum_med      = median(momentum),
      discount_rate_med = median(discount_rate),
      coupon_trip_share = mean(coupon_trip_share),
      private_share_med = median(private_share),
      fuel_share_mean   = mean(fuel_share),
      fuel_buyers       = mean(fuel_share > 0),
      fresh_share_med   = median(fresh_share),
      drug_gm_share_med = median(drug_gm_share),
      campaigns_mean    = mean(campaigns_received),
      got_campaign      = mean(campaigns_received > 0),
      redeemed_coupon   = mean(coupons_redeemed > 0),
      PC1 = mean(PC1), PC2 = mean(PC2), PC3 = mean(PC3),
      # validation (holdout)
      return_rate       = mean(retained),
      not_returned      = sum(retained == 0),
      faded_rate        = mean(faded),
      feature_monthly   = mean(feature_monthly),
      holdout_monthly   = mean(holdout_monthly),
      holdout_change    = sum(holdout_monthly) / sum(feature_monthly) - 1,
      has_demographics  = mean(has_demographics),
      .groups = "drop"
    )
}

cluster_profile <- profile(seg, cluster)
segment_profile <- profile(seg, segment)

# Demographic description, among the households that have demographics
demo_profile <- seg %>%
  filter(has_demographics) %>%
  group_by(segment) %>%
  summarise(
    n_with_demo  = n(),
    has_kids     = mean(kids_count != "0"),
    size_3plus   = mean(household_size %in% c("3", "4", "5+")),
    single       = mean(household_size == "1"),
    income_75k   = mean(as.integer(income) >= 6),
    income_u35k  = mean(as.integer(income) <= 3),
    age_45plus   = mean(as.integer(age) >= 4),
    .groups = "drop"
  )

# Average spend per household in each calendar month, by segment. Jan-Sep is
# the feature period; Oct-Dec is the holdout and shows what happened next.
monthly <- load_transactions() %>%
  mutate(date = as.Date(transaction_timestamp)) %>%
  filter(date < as.Date("2018-01-01")) %>%     # a few late Dec 31 purchases fall on Jan 1 in UTC
  mutate(month = lubridate::month(date)) %>%
  inner_join(seg %>% select(household_id, segment), by = "household_id") %>%
  count(segment, month, wt = sales_value, name = "sales") %>%
  left_join(count(seg, segment, name = "households"), by = "segment") %>%
  mutate(spend_per_household = sales / households, period = if_else(month <= 9, "feature", "holdout"))

crosswalk <- seg %>% count(cluster, segment) %>% pivot_wider(names_from = segment, values_from = n, values_fill = 0)

saveRDS(
  list(
    households = seg, cluster_profile = cluster_profile, segment_profile = segment_profile,
    demo_profile = demo_profile, crosswalk = crosswalk, monthly = monthly,
    rule = list(momentum_cut = MOMENTUM_CUT, recency_cut = RECENCY_CUT),
    levels = SEGMENT_LEVELS
  ),
  file.path(DIR_PROC, "segments.rds")
)

show <- function(x) x %>% mutate(across(where(is.double), ~ signif(.x, 3))) %>% as.data.frame() %>% print()
cat("== Cluster profile ==\n"); show(cluster_profile)
cat("\n== Segment profile ==\n"); show(segment_profile)
cat("\n== Demographics (where known) ==\n"); show(demo_profile)
cat("\n== Cluster -> segment ==\n"); print(as.data.frame(crosswalk))
cat("\n== Monthly spend per household ==\n"); monthly %>% select(segment, month, spend_per_household) %>% pivot_wider(names_from = month, values_from = spend_per_household) %>% show()
