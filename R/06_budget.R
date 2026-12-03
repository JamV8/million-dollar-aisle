# 06_budget.R
# How should $1,000,000 be split across the six segments?
#
# We do not know how each segment responds to marketing: the retailer never ran
# a randomized test (section 2 shows its past campaigns cannot answer this).
# So instead of defending one split with one set of guesses, we:
#
#   1. write down a simple response model whose inputs come from the data
#      (value, predicted return, revenue at risk, headroom, coupon response);
#   2. describe what we do NOT know as ranges, not single numbers;
#   3. score 53,130 different splits (every way to divide the budget in 5%
#      steps) plus a set of named strategies, under 1,000 random draws from
#      those ranges;
#   4. take the split that does best on average, refine it to 1% steps, and
#      check that it is never far from the best split in any one draw.
#
# Input : segments.rds, logistic.rds, raw transactions and campaign tables
# Output: data/processed/budget.rds

source(here::here("R", "00_setup.R"))

seg_out <- readRDS(file.path(DIR_PROC, "segments.rds"))
log_out <- readRDS(file.path(DIR_PROC, "logistic.rds"))
SEGMENTS <- seg_out$levels

# ---- Business assumptions (stated, not estimated) ---------------------------
BUDGET        <- 1e6
PANEL_FACTOR  <- 100    # the 2,446 panel households stand for ~244,600 customers
CONTROL_SHARE <- 0.10   # every segment keeps a 10% no-contact control group
N_DRAWS       <- 1000   # random draws of the unknown response parameters
STEP          <- 0.05   # budget shares are searched in 5% steps

# What we do not know, as ranges. Each draw picks one value of each.
RANGES <- tribble(
  ~parameter, ~low,  ~high, ~meaning,
  "delta",    0.05,  0.50,  "share of at-risk revenue a responsive household can be kept from losing",
  "gamma",    0.01,  0.10,  "share of headroom a responsive household can be grown into in a year",
  "kappa",    2,     25,    "dollars per household that buy 63% of the possible effect",
  "theta",    0,     1,     "how much bigger offers must be for bigger spenders (0 = same, 1 = proportional)",
  "shape",    0.6,   2,     "response curve: below 1 the first dollars work best, above 1 small amounts do little",
  "lambda",   0,     0.7,   "how far coupon history is shrunk toward 'all segments respond alike'",
  "margin",   0.22,  0.32,  "gross margin on incremental sales"
)

# =============================================================================
# 1. Household inputs (all from the data)
# =============================================================================
hh <- seg_out$households %>%
  left_join(log_out$scores, by = "household_id") %>%
  mutate(annual_spend = monetary * 12 / 9)   # Jan-Sep run-rate, annualized

# Fading: among households that DID return, how many dropped below half their
# run-rate, and how much of their spend did those households lose?
fade <- hh %>%
  filter(retained == 1) %>%
  group_by(segment) %>%
  summarise(fade_rate = mean(faded),
            fade_depth = mean(1 - pmin(holdout_monthly / feature_monthly, 1)[faded]),
            .groups = "drop")

# Coupon response: of the households that were sent a campaign, how many
# redeemed at least one coupon? This is the only direct evidence of who
# reacts to marketing at all.
coupon <- hh %>%
  group_by(segment) %>%
  summarise(recipients = sum(campaigns_received > 0),
            redeemers  = sum(campaigns_received > 0 & coupons_redeemed > 0),
            .groups = "drop") %>%
  mutate(redeem_rate = redeemers / recipients)

# "Full-shop" benchmark: the 75th percentile household. Headroom is the gap
# between a household and that benchmark (zero if it already spends more).
BENCHMARK <- unname(quantile(hh$annual_spend, 0.75))

hh <- hh %>%
  left_join(fade, by = "segment") %>%
  mutate(
    # Expected revenue lost next year if we do nothing:
    #   leaves entirely (model probability) + stays but fades (segment rate)
    at_risk  = annual_spend * ((1 - p_return) + p_return * fade_rate * fade_depth),
    # Room to grow, counted only if the household is still a customer
    headroom = pmax(BENCHMARK - annual_spend, 0) * p_return
  )

seg_inputs <- hh %>%
  group_by(segment) %>%
  summarise(
    households        = n(),
    annual_spend      = mean(annual_spend),
    predicted_return  = mean(p_return),
    observed_return   = mean(retained),
    at_risk_per_hh    = mean(at_risk),
    headroom_per_hh   = mean(headroom),
    campaigns_per_hh  = mean(campaigns_received),
    .groups = "drop"
  ) %>%
  left_join(fade, by = "segment") %>%
  left_join(coupon, by = "segment") %>%
  mutate(customers        = households * PANEL_FACTOR,
         revenue_scaled   = annual_spend * customers,
         at_risk_scaled   = at_risk_per_hh * customers,
         headroom_scaled  = headroom_per_hh * customers)

n_seg   <- seg_inputs$households
seg_idx <- as.integer(hh$segment)
TREATED_PER_PANEL_HH <- PANEL_FACTOR * (1 - CONTROL_SHARE)   # real treated customers per panel household

# =============================================================================
# 2. Can the retailer's own campaign history tell us the response? (No.)
# =============================================================================
# The four large "Type A" campaigns each reached about 1,000 panel households.
# For each one we compare the change in weekly spend (6 weeks before vs 6 weeks
# after the start) between recipients and non-recipients of the same segment.
# If campaigns were randomized this difference-in-differences would be the
# causal lift. They were not: recipients were chosen because they spend more.
tx_daily <- load_transactions() %>%
  mutate(date = as.Date(transaction_timestamp)) %>%
  semi_join(hh, by = "household_id") %>%
  group_by(household_id, date) %>%
  summarise(spend = sum(sales_value), .groups = "drop")

type_a <- campaign_descriptions %>%
  filter(campaign_type == "Type A", start_date >= as.Date("2017-02-01"))
WINDOW <- 42

did_rows <- map_dfr(seq_len(nrow(type_a)), function(k) {
  start <- type_a$start_date[k]
  got   <- campaigns %>% filter(campaign_id == type_a$campaign_id[k]) %>% distinct(household_id) %>% mutate(recipient = TRUE)
  pre   <- tx_daily %>% filter(date >= start - WINDOW, date < start) %>% count(household_id, wt = spend, name = "pre")
  post  <- tx_daily %>% filter(date >= start, date < start + WINDOW) %>% count(household_id, wt = spend, name = "post")
  hh %>% select(household_id, segment) %>%
    left_join(got, by = "household_id") %>% left_join(pre, by = "household_id") %>% left_join(post, by = "household_id") %>%
    mutate(recipient = coalesce(recipient, FALSE),
           pre = coalesce(pre, 0) / (WINDOW / 7), post = coalesce(post, 0) / (WINDOW / 7),
           change = post - pre, campaign_id = type_a$campaign_id[k])
})

did_estimate <- function(d) {
  d %>% group_by(segment) %>%
    summarise(recipient_rows = sum(recipient),
              pre_recipients = mean(pre[recipient]), pre_others = mean(pre[!recipient]),
              did = mean(change[recipient]) - mean(change[!recipient]), .groups = "drop")
}
set.seed(SEED)
did_boot <- map_dfr(1:500, function(b) {
  ids <- tibble(household_id = sample(unique(did_rows$household_id), replace = TRUE))
  did_estimate(inner_join(ids, did_rows, by = "household_id", relationship = "many-to-many")) %>% select(segment, did)
})
campaign_did <- did_estimate(did_rows) %>%
  left_join(did_boot %>% group_by(segment) %>%
              summarise(did_low = quantile(did, 0.025, na.rm = TRUE), did_high = quantile(did, 0.975, na.rm = TRUE), .groups = "drop"),
            by = "segment") %>%
  mutate(did_pct = did / pre_recipients)

# =============================================================================
# 3. The response model
# =============================================================================
# For a household i in segment s that receives b dollars of marketing:
#
#   extra sales_i(b) = ceiling_i * (1 - exp(-(b / kappa_s) ^ shape))
#
#   ceiling_i = r_s * (delta * at_risk_i + gamma * headroom_i)
#   kappa_s   = kappa * (segment spend / average spend) ^ theta
#
# r_s is the segment's coupon redemption rate (with its sampling uncertainty),
# shrunk toward the overall rate by lambda. The effect can never exceed the
# ceiling. With shape = 1 every extra dollar does a little less than the one
# before; with shape > 1 a household needs a minimum amount before it reacts,
# which punishes spreading the money too thin.
set.seed(SEED)
log_unif <- function(n, lo, hi) exp(runif(n, log(lo), log(hi)))
rng <- function(p) RANGES[RANGES$parameter == p, c("low", "high")] %>% unlist()
draws <- tibble(
  delta  = runif(N_DRAWS, rng("delta")[1],  rng("delta")[2]),
  gamma  = runif(N_DRAWS, rng("gamma")[1],  rng("gamma")[2]),
  kappa  = log_unif(N_DRAWS, rng("kappa")[1], rng("kappa")[2]),
  theta  = runif(N_DRAWS, rng("theta")[1],  rng("theta")[2]),
  shape  = runif(N_DRAWS, rng("shape")[1],  rng("shape")[2]),
  lambda = runif(N_DRAWS, rng("lambda")[1], rng("lambda")[2]),
  margin = runif(N_DRAWS, rng("margin")[1], rng("margin")[2])
)
# Redemption rate per segment: Beta posterior (uniform prior) of redeemers / recipients
r_draws <- sapply(seq_along(SEGMENTS), function(s)
  rbeta(N_DRAWS, 1 + coupon$redeemers[s], 1 + coupon$recipients[s] - coupon$redeemers[s]))
r_pooled <- sum(coupon$redeemers) / sum(coupon$recipients)

spend_ratio <- seg_inputs$annual_spend / mean(hh$annual_spend)

# Parameters of one draw, in the form the two evaluators below need.
draw_parts <- function(d) {
  p <- draws[d, ]
  r_eff <- p$lambda * r_pooled + (1 - p$lambda) * r_draws[d, ]
  list(margin  = p$margin, shape = p$shape,
       kappa_s = p$kappa * spend_ratio^p$theta,
       ceiling = r_eff[seg_idx] * (p$delta * hh$at_risk + p$gamma * hh$headroom))
}

# ---- 3a. Splits across segments (equal dollars per household inside a segment)
units <- round(1 / STEP)
compositions <- function(total, parts) {
  if (parts == 1) return(matrix(total, 1, 1))
  do.call(rbind, lapply(0:total, function(k) cbind(k, compositions(total - k, parts - 1))))
}
grid <- compositions(units, length(SEGMENTS))            # 53,130 rows of 5% units
colnames(grid) <- SEGMENTS
steps <- 0:units
# dollars per treated household when a segment gets k units of the budget
dollars_per_hh <- outer(seq_along(SEGMENTS), steps, function(s, k) BUDGET * steps[k + 1] * STEP / (n_seg[s] * TREATED_PER_PANEL_HH))
lookup_index <- cbind(rep(seq_along(SEGMENTS), each = nrow(grid)), as.vector(grid) + 1)

# ---- 3b. Named strategies (any household-level weighting) -------------------
by_segment_share <- function(shares) (shares / n_seg)[seg_idx]
top_half_return  <- as.numeric(hh$p_return >= median(hh$p_return))
strategies <- list(
  "Equal per household"                  = rep(1, nrow(hh)),
  "Equal per segment"                    = by_segment_share(rep(1 / 6, 6)),
  "Proportional to sales"                = hh$annual_spend,
  "Most likely to return first"          = top_half_return,
  "Least likely to return first"         = 1 - hh$p_return,
  "Expected churn loss (value x risk)"   = hh$annual_spend * (1 - hh$p_return),
  "Status quo (past campaign targeting)" = hh$campaigns_received,
  "Proportional to revenue at risk"      = hh$at_risk,
  "Proportional to headroom"             = hh$headroom,
  "Assignment example (30 / 55 / 15)"    = by_segment_share(c(0.30 * n_seg[1:3] / sum(n_seg[1:3]), 0.55, 0.15 * n_seg[5:6] / sum(n_seg[5:6]))),
  "Defend, then grow (first draft)"      = by_segment_share(c(0.183, 0.191, 0.226, 0.300, 0.080, 0.020)),
  "Growth first"                         = by_segment_share(c(0.10, 0.10, 0.10, 0.45, 0.20, 0.05)),
  "Retention first"                      = by_segment_share(c(0.10, 0.10, 0.40, 0.10, 0.15, 0.15))
)
for (s in seq_along(SEGMENTS)) strategies[[paste("All in:", SEGMENTS[s])]] <- as.numeric(seg_idx == s)
strategy_weights <- sapply(strategies, function(w) w / sum(w))           # households x strategies
strategy_shares  <- t(rowsum(strategy_weights, seg_idx))                 # strategies x segments
colnames(strategy_shares) <- SEGMENTS
strategy_dollars <- BUDGET * strategy_weights / TREATED_PER_PANEL_HH     # $ per treated household

# =============================================================================
# 4. Monte Carlo: every split, every draw
# =============================================================================
grid_profit  <- matrix(0, nrow(grid), N_DRAWS)
named_profit <- matrix(0, length(strategies), N_DRAWS, dimnames = list(names(strategies), NULL))
ceiling_sum  <- matrix(0, N_DRAWS, length(SEGMENTS))   # kept for the refinement step
kappa_draws  <- matrix(0, N_DRAWS, length(SEGMENTS))

for (d in seq_len(N_DRAWS)) {
  part <- draw_parts(d)
  cap  <- as.vector(rowsum(part$ceiling, seg_idx)) * TREATED_PER_PANEL_HH       # max extra sales per segment
  ceiling_sum[d, ] <- cap
  kappa_draws[d, ] <- part$kappa_s
  gain <- cap * (1 - exp(-(dollars_per_hh / part$kappa_s)^part$shape))           # segments x steps
  grid_profit[, d] <- part$margin * rowSums(matrix(gain[lookup_index], ncol = length(SEGMENTS))) - BUDGET
  reach <- 1 - exp(-(strategy_dollars / part$kappa_s[seg_idx])^part$shape)       # households x strategies
  named_profit[, d] <- part$margin * TREATED_PER_PANEL_HH * colSums(part$ceiling * reach) - BUDGET
}

winner <- apply(grid_profit, 2, which.max)

# ---- Refine the best 5% split to 1% steps -----------------------------------
# Profit of any split of the budget (a vector of six shares) in every draw.
profit_of <- function(shares) {
  b <- matrix(BUDGET * shares / (n_seg * TREATED_PER_PANEL_HH), N_DRAWS, length(SEGMENTS), byrow = TRUE)
  draws$margin * rowSums(ceiling_sum * (1 - exp(-(b / kappa_draws)^draws$shape))) - BUDGET
}
start <- grid[which.max(rowMeans(grid_profit)), ] * STEP
# Hill-climb: move 1% from one segment to another while the average improves.
refined <- start
repeat {
  moves <- expand_grid(from = seq_along(SEGMENTS), to = seq_along(SEGMENTS)) %>% filter(from != to, refined[from] >= 0.01)
  trial <- pmap_dbl(moves, function(from, to) { s <- refined; s[from] <- s[from] - 0.01; s[to] <- s[to] + 0.01; mean(profit_of(s)) })
  if (max(trial) <= mean(profit_of(refined)) + 1) break
  best_move <- moves[which.max(trial), ]
  refined[best_move$from] <- refined[best_move$from] - 0.01
  refined[best_move$to]   <- refined[best_move$to] + 0.01
}
refined <- round(refined, 2)
refined_profit <- profit_of(refined)
best_per_draw  <- pmax(apply(grid_profit, 2, max), refined_profit)

score <- function(profit) {
  regret <- sweep(-profit, 2, best_per_draw, "+")       # dollars left on the table vs that draw's best split
  # efficiency: extra sales as a share of the best split's extra sales in the same draw
  eff <- sweep(profit + BUDGET, 2, best_per_draw + BUDGET, "/")
  tibble(mean_profit = rowMeans(profit),
         efficiency  = rowMeans(eff),
         p10_efficiency = apply(eff, 1, quantile, 0.10),
         p10_profit  = apply(profit, 1, quantile, 0.10),
         p90_profit  = apply(profit, 1, quantile, 0.90),
         prob_pays_back = rowMeans(profit > 0),
         mean_regret = rowMeans(regret),
         p90_regret  = apply(regret, 1, quantile, 0.90),
         max_regret  = apply(regret, 1, max))
}
grid_score <- bind_cols(as_tibble(grid * STEP), score(grid_profit)) %>%
  mutate(split_id = row_number(),
         rank_mean = rank(-mean_profit), rank_regret = rank(p90_regret))
named_score <- bind_cols(tibble(strategy = names(strategies)), as_tibble(strategy_shares), score(named_profit)) %>%
  mutate(beats_share_of_grid = map_dbl(mean_profit, ~ mean(grid_score$mean_profit < .x)))

refined_score <- bind_cols(tibble(strategy = "Recommended (simulation optimum, 1% steps)"),
                           as_tibble(t(setNames(refined, SEGMENTS))), score(matrix(refined_profit, nrow = 1))) %>%
  mutate(beats_share_of_grid = mean(grid_score$mean_profit < mean_profit))
named_score <- bind_rows(refined_score, named_score)
named_profit <- rbind("Recommended (simulation optimum, 1% steps)" = refined_profit, named_profit)

best_mean   <- grid_score %>% slice_max(mean_profit, n = 1, with_ties = FALSE)
best_robust <- grid_score %>% slice_min(p90_regret, n = 1, with_ties = FALSE)

# How the per-draw winners are spread: if the best split changes wildly from
# draw to draw, the answer depends on the unknowns; if not, it is robust.
winner_shares <- as_tibble(grid[winner, , drop = FALSE] * STEP) %>%
  pivot_longer(everything(), names_to = "segment", values_to = "share") %>%
  mutate(segment = factor(segment, SEGMENTS)) %>%
  group_by(segment) %>%
  summarise(p10 = quantile(share, 0.10), p25 = quantile(share, 0.25), median = median(share),
            p75 = quantile(share, 0.75), p90 = quantile(share, 0.90), mean = mean(share), .groups = "drop")

# Which unknown moves the answer? Split the draws at each parameter's median
# and find the best split in each half.
sensitivity <- map_dfr(names(draws), function(p) {
  map_dfr(c("low", "high"), function(half) {
    keep <- if (half == "low") draws[[p]] <= median(draws[[p]]) else draws[[p]] > median(draws[[p]])
    m <- rowMeans(grid_profit[, keep, drop = FALSE])
    rec <- mean(refined_profit[keep])
    bind_cols(tibble(parameter = p, half = half,
                     recommended_profit = rec, best_profit = max(m),
                     recommended_efficiency = mean((refined_profit[keep] + BUDGET) / (best_per_draw[keep] + BUDGET)),
                     grid_splits_beating_it = sum(m > rec)),
              as_tibble(t(grid[which.max(m), ] * STEP)))
  })
})

# =============================================================================
# 5. The recommended split, in dollars, with break-even and test design
# =============================================================================
MARGIN_MID <- mean(rng("margin"))
recommended <- seg_inputs %>%
  transmute(segment, households, customers, annual_spend, predicted_return, observed_return,
            at_risk_per_hh, headroom_per_hh, redeem_rate,
            share = refined,
            allocation = share * BUDGET,
            treated = customers * (1 - CONTROL_SHARE),
            dollars_per_treated = allocation / treated,
            # extra sales each treated household must add for the spend to pay for itself
            breakeven_sales = dollars_per_treated / MARGIN_MID,
            breakeven_lift  = breakeven_sales / annual_spend)

# Test design: 12-week spend, treated vs 10% control, adjusted for the same
# household's spend in the 12 weeks before (which removes most of the noise).
test_window <- tx_daily %>%
  mutate(period = case_when(date >= CUTOFF & date < CUTOFF + 84 ~ "during",
                            date >= CUTOFF - 84 & date < CUTOFF ~ "before")) %>%
  filter(!is.na(period)) %>%
  count(household_id, period, wt = spend, name = "spend") %>%
  pivot_wider(names_from = period, values_from = spend, values_fill = 0)
test_design <- hh %>% select(household_id, segment) %>%
  left_join(test_window, by = "household_id") %>%
  mutate(across(c(before, during), ~ coalesce(.x, 0))) %>%
  group_by(segment) %>%
  summarise(sd_12wk = sd(during), mean_12wk = mean(during), correlation = cor(before, during), .groups = "drop") %>%
  left_join(recommended %>% select(segment, customers, treated, dollars_per_treated, breakeven_sales), by = "segment") %>%
  mutate(control = customers * CONTROL_SHARE,
         # smallest true lift (dollars per household over 12 weeks) the test finds 80% of the time at 5% significance
         detectable_lift = (qnorm(0.975) + qnorm(0.80)) * sd_12wk * sqrt(1 - correlation^2) * sqrt(1 / treated + 1 / control),
         detectable_pct  = detectable_lift / mean_12wk)

# =============================================================================
# 6. Save and print
# =============================================================================
set.seed(SEED)
cloud <- grid_score %>% slice_sample(n = 4000) %>% bind_rows(best_mean, best_robust) %>% distinct(split_id, .keep_all = TRUE)

saveRDS(
  list(
    settings = list(budget = BUDGET, panel_factor = PANEL_FACTOR, control_share = CONTROL_SHARE,
                    n_draws = N_DRAWS, step = STEP, benchmark = BENCHMARK, margin_mid = MARGIN_MID,
                    r_pooled = r_pooled, n_splits = nrow(grid)),
    ranges = RANGES, draws = draws, seg_inputs = seg_inputs, campaign_did = campaign_did,
    households = hh %>% select(household_id, segment, annual_spend, p_return, at_risk, headroom),
    named_score = named_score, named_profit = named_profit,
    grid_top = grid_score %>% slice_max(mean_profit, n = 200), grid_cloud = cloud,
    grid_summary = summary(grid_score$mean_profit),
    best_mean = best_mean, best_robust = best_robust, refined = setNames(refined, SEGMENTS),
    refined_profit = refined_profit, best_per_draw = best_per_draw,
    winner_shares = winner_shares, sensitivity = sensitivity,
    recommended = recommended, test_design = test_design
  ),
  file.path(DIR_PROC, "budget.rds")
)

options(width = 200)
show <- function(x) x %>% mutate(across(where(is.double), ~ signif(.x, 3))) %>% as.data.frame() %>% print()
cat("== Segment inputs ==\n"); show(seg_inputs %>% select(segment, households, annual_spend, predicted_return, at_risk_per_hh, headroom_per_hh, fade_rate, fade_depth, redeem_rate, campaigns_per_hh))
cat("\n== Past campaigns: recipients vs non-recipients, change in weekly spend ($) ==\n"); show(campaign_did)
cat("\n== Named strategies ==\n"); show(named_score %>% arrange(desc(mean_profit)) %>% select(strategy, all_of(SEGMENTS), efficiency, p10_efficiency, mean_profit, prob_pays_back, mean_regret, p90_regret, beats_share_of_grid))
cat("\n== Best split on average / most robust split ==\n"); show(bind_rows(best_mean, best_robust))
cat("\n== Top 10 splits by average profit ==\n"); show(grid_score %>% slice_max(mean_profit, n = 10) %>% select(all_of(SEGMENTS), efficiency, mean_profit, prob_pays_back, p90_regret, rank_regret))
cat("\n== Share each segment gets in the winning split, across draws ==\n"); show(winner_shares)
cat("\n== Sensitivity: best split when each unknown is low vs high ==\n"); show(sensitivity)
cat("\n== Recommended allocation ==\n"); show(recommended)
cat("\n== Test design ==\n"); show(test_design)
