# install required packages
options(repos = c(CRAN = "https://cloud.r-project.org"))

packages <- c(
  "ggplot2", "dplyr", "tidyr", "tibble",
  "vegan", "car", "ggtext", "BiocManager"
)

missing_packages <- packages[
  !vapply(packages, requireNamespace, logical(1), quietly = TRUE)
]

if (length(missing_packages) > 0) {
  install.packages(missing_packages)
}

# install Bioconductor packages and maaslin3 if not already installed
if (!requireNamespace("maaslin3", quietly = TRUE)) {
  BiocManager::install(
    "biobakery/maaslin3",
    ask = FALSE,
    update = FALSE
  )
}