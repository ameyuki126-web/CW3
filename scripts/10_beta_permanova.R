library(vegan)
library(dplyr)

data <- readRDS("outputs/rds/prepared_data.rds")
distances <- readRDS("outputs/rds/beta_distances.rds")

set.seed(123)
permanova_results <- list()
dispersion_results <- list()

for (metric in names(distances)) {
  distance <- distances[[metric]]
  
  # margin: control two other variables
  result <- adonis2(
    distance ~ City + Cutotype + Age,
    data = data$meta,
    permutations = 999,
    by = "margin"
  )
  
  tab <- as.data.frame(result)
  permanova_results[[metric]] <- data.frame(
    Metric = metric,
    Factor = rownames(tab),
    DF = tab$Df,
    R2 = tab$R2,
    Pseudo_F = tab$F,
    p_value = tab[["Pr(>F)"]]
  ) |>
    filter(Factor %in% c("City", "Cutotype", "Age"))
  
  # dispersion
  for (variable in c("City", "Cutotype")) {
    dispersion <- betadisper(
      distance,
      group = data$meta[[variable]],
      bias.adjust = TRUE
    )
    dispersion_test <- permutest(dispersion, permutations = 999)$tab
    
    dispersion_results[[paste(metric, variable)]] <- data.frame(
      Metric = metric,
      Factor = variable,
      F_statistic = dispersion_test[1, "F"],
      p_value = dispersion_test[1, "Pr(>F)"]
    )
  }
}

permanova_results <- bind_rows(permanova_results)
dispersion_results <- bind_rows(dispersion_results)

write.csv(
  permanova_results,
  "outputs/permanova_results.csv",
  row.names = FALSE
)
write.csv(
  dispersion_results,
  "outputs/beta_dispersion_results.csv",
  row.names = FALSE
)

print(permanova_results)