# Facet (split) the bar chart by the categorical variable Cutotype to visualize 
# the compositional differences between microbial sub-communities

# load packages and processed data (in script1)
library(ggplot2)
library(dplyr)
library(tidyr)
library(tibble)
library(ggtext)

data <- readRDS("outputs/rds/prepared_data.rds")
relative <- data$relative
meta <- data$meta

# select top10 species using means of relative abundance
mean_abundance <- sort(colMeans(relative), decreasing = TRUE)
top10 <- names(mean_abundance)[1:10]

write.csv(
  data.frame(Species = top10, MeanRelativeAbundance = mean_abundance[top10]),
  "outputs/top10_species.csv",
  row.names = FALSE
)

# transfer relative abundance to long format for taxonomy plot
plot_data <- as.data.frame(relative, check.names = FALSE) |>
  rownames_to_column("Sample") |>
  pivot_longer(-Sample, names_to = "Species", values_to = "Abundance") |>
  mutate(
    Species = if_else(Species %in% top10, Species, "Minor/unclassified")
  ) |>
  group_by(Sample, Species) |>
  summarise(Abundance = sum(Abundance) * 100, .groups = "drop") |>
  left_join(rownames_to_column(meta, "Sample"), by = "Sample")

plot_data$Sample <- factor(plot_data$Sample, levels = rownames(meta))
plot_data$Species <- factor(
  plot_data$Species,
  levels = c(top10, "Minor/unclassified")
)

legend_labels <- function(x) {
  ifelse(x == "Minor/unclassified", x, paste0("*", x, "*"))
}

taxa_plot <- ggplot(plot_data, aes(Sample, Abundance, fill = Species)) +
  geom_col(width = 1) +
  facet_grid(~ Cutotype, scales = "free_x", space = "free_x") +
  scale_fill_brewer(palette = "Paired", labels = legend_labels) +
  scale_y_continuous(expand = c(0, 0)) +
  labs(
    title = "Skin microbiome species composition by Cutotype",
    x = "Sample",
    y = "Relative abundance (%)",
    fill = "Species"
  ) +
  theme_classic(base_size = 12) +
  theme(
    axis.text.x = element_text(angle = 90, size = 5, hjust = 1),
    legend.text = ggtext::element_markdown()
  )

ggsave("outputs/02_taxonomy.png", taxa_plot, width = 16, height = 8, dpi = 300)