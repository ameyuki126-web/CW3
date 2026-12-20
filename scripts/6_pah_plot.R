library(ggplot2)
library(dplyr)

data <- readRDS("outputs/rds/prepared_data.rds")
selected <- read.csv("outputs/pah/pah_summary.csv") |>
  arrange(q_value, p_value) |>
  slice_head(n = 5)

for (i in seq_len(nrow(selected))) {
  row <- selected[i, ]
  
  plot_data <- data.frame(
    Concentration = data$pah[[row$PAH]],
    Abundance = data$relative[, row$Species] * 100
  )
  
  p <- ggplot(plot_data, aes(Concentration, Abundance)) +
    geom_point(alpha = 0.65, size = 1.8) +
    geom_smooth(method = "lm", formula = y ~ x, color = "#2A6F97") +
    labs(
      title = row$Species,
      subtitle = sprintf(
        "%s | Spearman rho = %.3f | q = %.3g",
        row$PAH, row$rho, row$q_value
      ),
      x = paste(row$PAH, "concentration"),
      y = "Relative abundance (%)",
      caption = "Line: descriptive linear trend; statistics: Spearman correlation."
    ) +
    theme_classic(base_size = 12) +
    theme(plot.title = element_text(face = "italic"))
  
  ggsave(
    sprintf("outputs/pah_plot/06_PAH_association_%02d.png", i),
    p, width = 7.5, height = 5.5, dpi = 300
  )
}