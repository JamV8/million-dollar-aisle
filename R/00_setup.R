# 00_setup.R
# Shared packages, constants, and helpers. Every other script sources this file.

suppressPackageStartupMessages({
  library(completejourney)
  library(tidyverse)
  library(here)
})

# ---- Study design -----------------------------------------------------------
# Feature (observation) period: 2017-01-01 through 2017-09-30
# Holdout period:               2017-10-01 through the end of the data
FEATURE_START <- as.Date("2017-01-01")
CUTOFF        <- as.Date("2017-10-01")   # first day of the holdout period
FEATURE_WEEKS <- as.numeric(difftime(CUTOFF, FEATURE_START, units = "weeks"))  # 39

SEED <- 167

# ---- Paths ------------------------------------------------------------------
DIR_RAW  <- here("data", "raw")
DIR_PROC <- here("data", "processed")
DIR_FIG  <- here("output", "figures")
for (d in c(DIR_RAW, DIR_PROC, DIR_FIG)) dir.create(d, recursive = TRUE, showWarnings = FALSE)

# ---- Data access ------------------------------------------------------------
# The assignment's starter code loads `transactions_sample`, a random 5% of
# purchase rows. We use the full 1.47M rows from the same package instead
# (see README, "Why the full data"). The download is cached so later runs are
# fast and work offline.
load_transactions <- function(sample_only = FALSE) {
  if (sample_only) {
    return(completejourney::transactions_sample)
  }
  cache <- file.path(DIR_RAW, "transactions_full.rds")
  if (!file.exists(cache)) {
    message("Downloading full transactions (one time, ~1.47M rows)...")
    saveRDS(completejourney::get_transactions(), cache)
  }
  readRDS(cache)
}

# ---- Segment colours (one place, used by every figure) ----------------------
# Checked for colour-blind separation; every chart also labels segments by name.
SEGMENT_COLORS <- c(
  "Everyday Regulars"       = "#257de0",
  "Stock-Up Households"     = "#00b894",
  "Slipping High-Spenders"  = "#ec4647",
  "Deal-Driven Occasionals" = "#f2a600",
  "Quick-Stop Shoppers"     = "#6a4ce2",
  "Nearly Gone"             = "#ee7fac"
)

# ---- Plot style -------------------------------------------------------------
theme_set(
  theme_minimal(base_size = 12) +
    theme(
      panel.grid.minor = element_blank(),
      plot.title = element_text(face = "bold"),
      plot.title.position = "plot",
      legend.position = "bottom"
    )
)
