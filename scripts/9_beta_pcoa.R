library(vegan)
library(ggplot2)
library(dplyr)
library(tibble)

data <- readRDS("outputs/rds/prepared_data.rds")

# Bray–Curtis 使用相对丰度；二元 Jaccard 使用出现/未出现
distances <- list(
  BrayCurtis = vegdist(data$relative, method = "bray"),
  Jaccard = vegdist(data$counts, method = "jaccard", binary = TRUE)
)

saveRDS(distances, "outputs/rds/beta_distances.rds")

for (metric in names(distances)) {
  distance <- distances[[metric]]
  
  write.csv(
    as.matrix(distance),
    paste0("outputs/distance_", metric, ".csv")
  )
  
  # Lingoes 校正处理非欧氏距离可能产生的负特征值
  ordination <- vegan::wcmdscale(
    distance,
    k = 2,
    eig = TRUE,
    add = "lingoes"
  )
  
  positive_eigenvalues <- ordination$eig[ordination$eig > 0]
  axis_percent <- 100 * ordination$eig[1:2] / sum(positive_eigenvalues)
  
  scores <- data.frame(
    Sample = rownames(ordination$points),
    PCoA1 = ordination$points[, 1],
    PCoA2 = ordination$points[, 2]
  ) |>
    left_join(rownames_to_column(data$meta, "Sample"), by = "Sample")
  
  write.csv(
    scores,
    paste0("outputs/PCoA_scores_", metric, ".csv"),
    row.names = FALSE
  )
  
  p <- ggplot(scores, aes(PCoA1, PCoA2, color = Cutotype)) +
    geom_point(size = 2.7, alpha = 0.8) +
    coord_equal() +
    labs(
      title = paste(metric, "PCoA"),
      subtitle = "Lingoes-corrected ordination",
      x = sprintf("PCoA1 (%.1f%%)", axis_percent[1]),
      y = sprintf("PCoA2 (%.1f%%)", axis_percent[2])
    ) +
    theme_classic(base_size = 12)
  
  ggsave(
    paste0("outputs/09_PCoA_", metric, ".png"),
    p, width = 7, height = 6, dpi = 300
  )
}