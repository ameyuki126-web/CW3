library(vegan)
library(dplyr)
library(ggplot2)

data <- readRDS("outputs/rds/prepared_data.rds")
counts <- data$counts
library_size <- rowSums(counts)
chosen_depth <- min(library_size)

# Take denser points in the low-depth interval
# and display the curve in the high-depth interval.
candidate_depths <- sort(unique(c(
  1000, 5000, 10000, 15000, 20000, 25000,
  chosen_depth,
  seq(50000, max(library_size), by = 50000),
  max(library_size)
)))

set.seed(123)
curve_list <- list()
k <- 1L

for (depth in candidate_depths) {
  eligible <- library_size >= depth
  x <- counts[eligible, , drop = FALSE]
  
  # Each depth is sampled 5 times, and take the average of Shannon
  shannon_repeats <- replicate(5, {
    sampled <- rrarefy(x, sample = depth)
    as.numeric(diversity(sampled, index = "shannon"))
  })
  shannon_repeats <- matrix(
    shannon_repeats,
    nrow = nrow(x),
    ncol = 5
  )
  curve_list[[k]] <- data.frame(
    Sample = rownames(x),
    Depth = depth,
    Shannon = rowMeans(shannon_repeats)
  )
  k <- k + 1L
}

# add endpoints
endpoints <- data.frame(
  Sample = rownames(counts),
  Depth = library_size,
  Shannon = diversity(counts, index = "shannon")
)

curve <- bind_rows(bind_rows(curve_list), endpoints) |>
  group_by(Sample, Depth) |>
  summarise(Shannon = mean(Shannon), .groups = "drop")

curve$Cutotype <- data$meta[curve$Sample, "Cutotype"]

p <- ggplot(curve, aes(Depth, Shannon, group = Sample, color = Cutotype)) +
  geom_line(alpha = 0.35, linewidth = 0.4) +
  geom_vline(
    xintercept = chosen_depth,
    linetype = "dashed",
    color = "black"
  ) +
  labs(
    title = "Shannon diversity rarefaction curves",
    subtitle = paste("Chosen depth:", chosen_depth, "reads per sample"),
    x = "Number of sampled reads",
    y = "Shannon Diversity Index"
  ) +
  theme_classic(base_size = 12)

ggsave("outputs/07_shannon_rarefaction.png", p, width = 9, height = 6, dpi = 300)
write.csv(curve, "outputs/rarefaction_curve.csv", row.names = FALSE)
saveRDS(chosen_depth, "outputs/rds/rarefaction_depth.rds")