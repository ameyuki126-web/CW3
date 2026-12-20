# load packages and data
library(ggplot2)
library(dplyr)

data <- readRDS("outputs/rds/prepared_data.rds")
res <- read.csv("outputs/maaslin3/maaslin_abundance_results.csv")

set.seed(123)

# choose two species from City and Cutotype separately
categorical_selected <- bind_rows(lapply(c("City", "Cutotype"), function(v) {
  res |>
    filter(metadata == v) |>
    arrange(pval_individual) |>
    distinct(Species, .keep_all = TRUE) |>
    slice_head(n = 2)
}))

# Select the two species with the smallest p-values for 
# positive and negative association with Age
age_selected <- bind_rows(
  res |>
    filter(metadata == "Age", coef > 0) |>
    arrange(pval_individual) |>
    slice_head(n = 2),
  res |>
    filter(metadata == "Age", coef < 0) |>
    arrange(pval_individual) |>
    slice_head(n = 2)
)

selected <- bind_rows(categorical_selected, age_selected)
write.csv(selected, "outputs/maaslin3/maaslin_selected_species.csv", row.names = FALSE)

# Generate the corresponding relative abundance chart 
# based on the previously selected species and their associated variables.
for (i in seq_len(nrow(selected))) {
  row <- selected[i, ]
  species <- row$Species
  variable <- row$metadata
  
  plot_data <- data$meta
  plot_data$Abundance <- data$relative[, species] * 100
  
  annotation <- sprintf(
    "Adjusted coefficient = %.3g; q = %.3g",
    row$coef, row$qval_individual
  )
  
  if (variable %in% c("City", "Cutotype")) {
    plot_data$Group <- plot_data[[variable]]
    
    p <- ggplot(plot_data, aes(Group, Abundance, fill = Group)) +
      geom_boxplot(outlier.shape = NA, width = 0.6, alpha = 0.6) +
      geom_jitter(width = 0.12, size = 1.4, alpha = 0.6) +
      labs(
        x = variable,
        subtitle = annotation,
        caption = "Coefficient and q-value: adjusted for City, Cutotype and Age."
      ) +
      theme(legend.position = "none")
  } else {
    p <- ggplot(plot_data, aes(Age, Abundance)) +
      geom_point(alpha = 0.65) +
      geom_smooth(method = "lm", formula = y ~ x, color = "#B23A48") +
      labs(
        x = "Age (years)",
        subtitle = annotation,
        caption = paste(
          "Line: unadjusted trend in relative abundance.",
          "Coefficient and q-value: adjusted MaAsLin3 abundance model.",
          sep = "\n"
        )
      )
  }
  
  p <- p +
    labs(title = species, y = "Relative abundance (%)") +
    theme_classic(base_size = 12) +
    theme(
      plot.title = element_text(face = "italic"),
      legend.position = "none"
    )
  
  ggsave(
    sprintf("outputs/04_%s_%02d.png", variable, i),
    p, width = 7.5, height = 5.5, dpi = 300
  )
}