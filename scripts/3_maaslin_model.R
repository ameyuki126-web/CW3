# load packages and data
library(maaslin3)
library(dplyr)

data <- readRDS("outputs/rds/prepared_data.rds")

# set unique number for species column
# and remain the correspondence of number/species
feature_map <- data.frame(
  Feature = sprintf("Sp%04d", seq_len(ncol(data$counts))),
  Species = colnames(data$counts)
)

model_input <- as.data.frame(data$counts)
colnames(model_input) <- feature_map$Feature

# abundance model fit (using maaslin3)
fit <- maaslin3(
  input_data = model_input,
  input_metadata = data$meta[, c("City", "Cutotype", "Age")],
  output = "outputs/maaslin3",
  formula = " ~ City + Cutotype + Age",
  normalization = "TSS", # total sum scaling
  transform = "LOG",
  min_prevalence = 0.10,
  standardize = FALSE,
  correction = "BH",
  max_significance = 0.05,
  median_comparison_abundance = FALSE,
  plot_summary_plot = FALSE,
  plot_associations = FALSE,
  cores = 1
)

results <- read.delim(
  "outputs/maaslin3/all_results.tsv",
  check.names = FALSE
) |>
  left_join(feature_map, by = c("feature" = "Feature"))

# Extract the results of abundance model
abundance_results <- results |>
  filter(
    model == "abundance",
    metadata %in% c("City", "Cutotype", "Age"),
    is.na(error) | error == "",
    !is.na(pval_individual),
    !is.na(qval_individual)
  )
write.csv(results, "outputs/maaslin3/maaslin_all_results.csv", row.names = FALSE)
write.csv(
  abundance_results,
  "outputs/maaslin3/maaslin_abundance_results.csv",
  row.names = FALSE
)