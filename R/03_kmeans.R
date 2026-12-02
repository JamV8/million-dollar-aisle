# 03_kmeans.R
# K-means on the first three principal-component scores, with diagnostics
# for choosing k.
#
# Input : data/processed/pca.rds, households.rds
# Output: data/processed/kmeans.rds  (diagnostics for k = 2..8, final fit, labels)

source(here::here("R", "00_setup.R"))
suppressPackageStartupMessages({
  library(cluster)   # silhouette
  library(fpc)       # clusterboot (bootstrap stability)
})

households <- readRDS(file.path(DIR_PROC, "households.rds"))
pca_out    <- readRDS(file.path(DIR_PROC, "pca.rds"))

Z <- as.matrix(pca_out$scores[, paste0("PC", 1:pca_out$n_pcs)])
D <- dist(Z)

# Adjusted Rand index: agreement between two partitions (1 = identical).
adj_rand <- function(a, b) {
  tab <- table(a, b); n <- sum(tab)
  s_ab <- sum(choose(tab, 2))
  s_a  <- sum(choose(rowSums(tab), 2))
  s_b  <- sum(choose(colSums(tab), 2))
  expected <- s_a * s_b / choose(n, 2)
  (s_ab - expected) / ((s_a + s_b) / 2 - expected)
}

# ---- Compare k = 2..8 -------------------------------------------------------
set.seed(SEED)
K_RANGE <- 2:8

diagnostics <- map_dfr(K_RANGE, function(k) {
  best <- kmeans(Z, centers = k, nstart = 50, iter.max = 100, algorithm = "Lloyd")

  # Stability 1: do single random starts land on the same answer as the best of 50?
  single_start_ari <- replicate(
    30, adj_rand(best$cluster, kmeans(Z, centers = k, nstart = 1, iter.max = 100, algorithm = "Lloyd")$cluster)
  )

  # Stability 2: re-cluster 100 bootstrap resamples; Jaccard similarity of each
  # original cluster to its best match (> 0.75 is conventionally "stable").
  boot <- clusterboot(
    Z, B = 100, bootmethod = "boot", clustermethod = kmeansCBI,
    krange = k, runs = 20, seed = SEED, count = FALSE
  )

  tibble(
    k = k,
    tot_withinss   = best$tot.withinss,
    var_explained  = best$betweenss / best$totss,
    avg_silhouette = mean(silhouette(best$cluster, D)[, "sil_width"]),
    smallest_n     = min(best$size),
    smallest_pct   = min(best$size) / nrow(Z),
    sizes          = paste(sort(best$size, decreasing = TRUE), collapse = " / "),
    ari_single_start_mean = mean(single_start_ari),
    ari_single_start_min  = min(single_start_ari),
    jaccard_min    = min(boot$bootmean),
    jaccard_mean   = mean(boot$bootmean)
  )
})

# ---- Final solution ---------------------------------------------------------
# k = 5. Reasoning (expanded in the report):
#  - Silhouette is essentially flat from k = 3 to k = 6 (0.25-0.26): households
#    form a continuum, so the statistic cannot pick k for us.
#  - k = 5 is the smallest k that separates the two different kinds of
#    high-value household AND the two different kinds of light household.
#    Each of the five groups calls for a different marketing action.
#  - Every cluster is large enough to act on (smallest = 8.6% of households)
#    and stable under bootstrap resampling.
K_FINAL <- 5

set.seed(SEED)
km <- kmeans(Z, centers = K_FINAL, nstart = 100, iter.max = 100, algorithm = "Lloyd")

# Relabel clusters 1..5 from highest to lowest median spend so that the
# numbering is reproducible and meaningful.
rank_by_spend <- households %>%
  mutate(raw = km$cluster) %>%
  group_by(raw) %>%
  summarise(med = median(monetary), .groups = "drop") %>%
  arrange(desc(med)) %>%
  mutate(cluster = row_number())

cluster <- rank_by_spend$cluster[match(km$cluster, rank_by_spend$raw)]
centers <- km$centers[rank_by_spend$raw, , drop = FALSE]
rownames(centers) <- rank_by_spend$cluster

sil <- silhouette(cluster, D)

saveRDS(
  list(
    diagnostics = diagnostics, k_final = K_FINAL,
    assignments = tibble(household_id = households$household_id, cluster = cluster,
                         silhouette = sil[, "sil_width"]),
    centers = centers,
    tot_withinss = km$tot.withinss, betweenss = km$betweenss, totss = km$totss
  ),
  file.path(DIR_PROC, "kmeans.rds")
)

print(diagnostics %>% mutate(across(where(is.double), ~ round(.x, 3))) %>% as.data.frame())
cat("\nFinal cluster sizes:\n"); print(table(cluster))
cat("Mean silhouette by cluster:\n"); print(round(tapply(sil[, "sil_width"], cluster, mean), 3))
