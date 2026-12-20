library(vegan)
library(ggplot2)
library(car)
library(dplyr)
library(tibble)

data <- readRDS("outputs/rds/prepared_data.rds")
depth <- readRDS("outputs/rds/rarefaction_depth.rds")

set.seed(123)
rarefied <- rrarefy(data$counts, sample = depth)

alpha <- data.frame(
  Sample = rownames(rarefied),
  Shannon = diversity(rarefied, index = "shannon"),
  Richness = specnumber(rarefied)
) |>
  left_join(rownames_to_column(data$meta, "Sample"), by = "Sample")

write.csv(alpha, "outputs/alpha_diversity.csv", row.names = FALSE)
saveRDS(rarefied, "outputs/rds/rarefied_counts.rds")

p <- ggplot(alpha, aes(Cutotype, Shannon, fill = Cutotype)) +
  geom_violin(trim = FALSE, alpha = 0.6) +
  geom_boxplot(width = 0.12, outlier.shape = NA) +
  geom_jitter(width = 0.08, alpha = 0.5, size = 1.2) +
  labs(
    title = "Shannon diversity by Cutotype",
    x = "Cutotype",
    y = "Shannon Diversity Index"
  ) +
  theme_classic(base_size = 12) +
  theme(legend.position = "none")

ggsave("outputs/08_shannon_violin.png", p, width = 6, height = 5, dpi = 300)

anova_results <- list()
models <- list()

for (metric in c("Shannon", "Richness")) {
  model <- lm(
    reformulate(c("City", "Cutotype", "Age"), response = metric),
    data = alpha
  )
  models[[metric]] <- model
  
  # Type II ANOVA
  tab <- as.data.frame(car::Anova(model, type = 2))
  
  anova_results[[metric]] <- data.frame(
    Metric = metric,
    Factor = rownames(tab),
    DF = tab$Df,
    F_statistic = tab[["F value"]],
    p_value = tab[["Pr(>F)"]]
  ) |>
    filter(Factor %in% c("City", "Cutotype", "Age"))
}

anova_results <- bind_rows(anova_results)
write.csv(anova_results, "outputs/alpha_anova.csv", row.names = FALSE)
print(anova_results)

pdf("outputs/08_anova_diagnostics.pdf", width = 10, height = 5)
par(mfrow = c(1, 2))
for (metric in names(models)) {
  plot(models[[metric]], which = c(1, 2), main = metric)
}
dev.off()