# 01_build_features.R
# Turn 1.47M purchase rows into one row per household.
#
# Input : completejourney transactions, products, demographics, campaigns,
#         coupon_redemptions
# Output: data/processed/households.rds  (one row per household)
#
# Features use ONLY the feature period (Jan 1 - Sep 30, 2017).
# The outcome and all "future" columns use ONLY the holdout (Oct 1 onward).

source(here::here("R", "00_setup.R"))

build_households <- function(sample_only = FALSE) {

  tx <- load_transactions(sample_only) %>%
    mutate(date = as.Date(transaction_timestamp)) %>%
    left_join(
      products %>% select(product_id, department, brand, product_category),
      by = "product_id"
    )

  # ---- Product roll-up ------------------------------------------------------
  # 31 raw departments are too many (and most are tiny). We roll them up into
  # six groups that describe WHY a household comes to the store.
  tx <- tx %>%
    mutate(
      dept_group = case_when(
        department == "FUEL" ~ "fuel",
        department %in% c("PRODUCE", "MEAT", "SEAFOOD", "DELI", "SALAD BAR",
                          "PASTRY", "CHEF SHOPPE") ~ "fresh",
        department %in% c("GROCERY", "MEAT-PCKGD", "SEAFOOD-PCKGD",
                          "FROZEN GROCERY", "NUTRITION") ~ "packaged",
        department %in% c("DRUG GM", "COSMETICS") ~ "drug_gm",
        TRUE ~ "other"
      )
    )

  feat <- tx %>% filter(date < CUTOFF)
  hold <- tx %>% filter(date >= CUTOFF)

  # ---- Trip-level table (one row per basket) --------------------------------
  trips <- feat %>%
    group_by(household_id, basket_id) %>%
    summarise(
      date = min(date),
      basket_value = sum(sales_value),
      used_coupon = any(coupon_disc > 0),
      .groups = "drop"
    )

  trip_feats <- trips %>%
    group_by(household_id) %>%
    summarise(
      frequency     = n(),                                   # shopping trips
      first_date    = min(date),
      last_date     = max(date),
      active_weeks  = n_distinct(floor(as.numeric(date - FEATURE_START) / 7)),
      coupon_trip_share = mean(used_coupon),
      .groups = "drop"
    ) %>%
    mutate(
      recency     = as.integer(CUTOFF - last_date),          # days since last trip
      tenure_days = as.integer(CUTOFF - first_date)          # days since first trip
    )

  # ---- Spend-level features -------------------------------------------------
  # Shelf price = what the items would have cost with no loyalty/retail markdown.
  # (completejourney stores discounts as positive numbers.)
  spend_feats <- feat %>%
    group_by(household_id) %>%
    summarise(
      monetary       = sum(sales_value),
      shelf_value    = sum(sales_value + retail_disc + coupon_match_disc),
      coupon_savings = sum(coupon_disc),
      n_products     = n_distinct(product_id[sales_value > 0]),
      n_categories   = n_distinct(product_category[sales_value > 0 & !is.na(product_category)]),
      n_departments  = n_distinct(department[sales_value > 0 & !is.na(department)]),
      n_stores       = n_distinct(store_id),
      private_spend  = sum(sales_value[brand == "Private"], na.rm = TRUE),
      fuel_spend     = sum(sales_value[dept_group == "fuel"]),
      fresh_spend    = sum(sales_value[dept_group == "fresh"]),
      packaged_spend = sum(sales_value[dept_group == "packaged"]),
      drug_gm_spend  = sum(sales_value[dept_group == "drug_gm"]),
      # Momentum: compare the last 3 months of the feature period with the first 6
      spend_early    = sum(sales_value[date <  as.Date("2017-07-01")]),
      spend_late     = sum(sales_value[date >= as.Date("2017-07-01")]),
      .groups = "drop"
    ) %>%
    mutate(
      discount_rate  = if_else(shelf_value > 0, 1 - monetary / shelf_value, 0),
      private_share  = if_else(monetary > 0, private_spend  / monetary, 0),
      fuel_share     = if_else(monetary > 0, fuel_spend     / monetary, 0),
      fresh_share    = if_else(monetary > 0, fresh_spend    / monetary, 0),
      packaged_share = if_else(monetary > 0, packaged_spend / monetary, 0),
      drug_gm_share  = if_else(monetary > 0, drug_gm_spend  / monetary, 0),
      # Monthly run-rate late vs early. +$10 keeps the ratio stable for tiny spenders.
      # 0 = flat, negative = slowing down, positive = speeding up.
      momentum       = log((spend_late / 3 + 10) / (spend_early / 6 + 10))
    )

  # ---- Marketing exposure and response (feature period only) ----------------
  camp_feats <- campaigns %>%
    inner_join(campaign_descriptions, by = "campaign_id") %>%
    filter(start_date < CUTOFF) %>%
    count(household_id, name = "campaigns_received")

  redeem_feats <- coupon_redemptions %>%
    filter(redemption_date < CUTOFF) %>%
    count(household_id, name = "coupons_redeemed")

  # ---- Outcome and holdout-period facts (never used as predictors) ----------
  hold_feats <- hold %>%
    group_by(household_id) %>%
    summarise(
      holdout_spend = sum(sales_value),
      holdout_trips = n_distinct(basket_id),
      .groups = "drop"
    )

  # ---- Assemble -------------------------------------------------------------
  households <- trip_feats %>%
    inner_join(spend_feats, by = "household_id") %>%
    left_join(camp_feats,   by = "household_id") %>%
    left_join(redeem_feats, by = "household_id") %>%
    left_join(hold_feats,   by = "household_id") %>%
    left_join(demographics, by = "household_id") %>%
    mutate(
      across(c(campaigns_received, coupons_redeemed, holdout_spend, holdout_trips),
             ~ replace_na(.x, 0)),
      avg_basket       = monetary / frequency,
      monthly_spend    = monetary / 9,
      has_demographics = !is.na(age),
      retained         = as.integer(holdout_trips > 0)
    ) %>%
    select(
      household_id, retained,
      # RFM core
      recency, frequency, monetary, avg_basket, monthly_spend,
      # engagement
      active_weeks, tenure_days, n_products, n_categories, n_departments, n_stores,
      momentum, spend_early, spend_late,
      # price and promotion behaviour
      discount_rate, coupon_trip_share, coupon_savings, private_share,
      campaigns_received, coupons_redeemed,
      # basket mix
      fuel_share, fresh_share, packaged_share, drug_gm_share,
      # future (validation only)
      holdout_spend, holdout_trips,
      # demographics (available for 801 households)
      has_demographics, age, income, home_ownership, marital_status,
      household_size, household_comp, kids_count,
      first_date, last_date
    ) %>%
    arrange(as.integer(household_id))

  households
}

# The appendix sample check sources this file only for build_households();
# it sets options(p3.define_only = TRUE) to skip the run below.
if (!isTRUE(getOption("p3.define_only"))) {
  households <- build_households()

  stopifnot(
    !anyDuplicated(households$household_id),
    all(households$recency >= 1),
    all(households$monetary >= 0)
  )

  saveRDS(households, file.path(DIR_PROC, "households.rds"))
  write_csv(households, file.path(DIR_PROC, "households.csv"))

  cat("Households:", nrow(households), "\n")
  cat("Retained:  ", sum(households$retained), sprintf("(%.1f%%)\n", 100 * mean(households$retained)))
  cat("Not retained:", sum(households$retained == 0), "\n")
  cat("With demographics:", sum(households$has_demographics), "\n\n")

  households %>%
    select(recency:drug_gm_share, -spend_early, -spend_late) %>%
    pivot_longer(everything()) %>%
    group_by(name) %>%
    summarise(min = min(value), q25 = quantile(value, .25), median = median(value),
              mean = mean(value), q75 = quantile(value, .75), max = max(value)) %>%
    mutate(across(where(is.numeric), ~ round(.x, 3))) %>%
    print(n = 40)
}
