library(dplyr)

data <- readRDS("outputs/rds/prepared_data.rds")

# Check whether the sample order is consistent
stopifnot(
  nrow(data$relative) == nrow(data$pah)
)

results <- vector("list", ncol(data$relative) * ncol(data$pah))
k <- 1L

for (species in colnames(data$relative)) {
  x <- data$relative[, species]
  
  for (pah in names(data$pah)) {
    y <- data$pah[[pah]]
    
    # Remove samples with missing or non-finite values
    valid <- is.finite(x) & is.finite(y)
    x_valid <- x[valid]
    y_valid <- y[valid]
    
    # Skip correlations with insufficient variation or observations
    if (
      length(x_valid) < 3 ||
      sd(x_valid) == 0 ||
      sd(y_valid) == 0
    ) {
      rho <- p_value <- NA_real_
    } else {
      test <- cor.test(
        x_valid, y_valid,
        method = "spearman",
        exact = FALSE
      )
      
      rho <- unname(test$estimate)
      p_value <- test$p.value
    }
    
    results[[k]] <- data.frame(
      Species = species,
      PAH = pah,
      rho = rho,
      p_value = p_value
    )
    
    k <- k + 1L
  }
}

# Apply BH correction across all species-PAH tests
results <- bind_rows(results) |>
  mutate(q_value = p.adjust(p_value, method = "BH"))

# Select the most significant species for each PAH
summary_table <- results |>
  filter(!is.na(q_value)) |>
  arrange(q_value, p_value, desc(abs(rho))) |>
  group_by(PAH) |>
  slice_head(n = 1) |>
  ungroup() |>
  arrange(q_value, p_value)

write.csv(results, "outputs/pah/pah_all_correlations.csv", row.names = FALSE)
write.csv(summary_table, "outputs/pah/pah_summary.csv", row.names = FALSE)

print(summary_table)