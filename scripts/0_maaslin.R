if (!requireNamespace("maaslin3", quietly = TRUE)) {

  if (!requireNamespace("remotes", quietly = TRUE)) {
    install.packages("remotes")
  }

  remotes::install_url(
    url = "https://github.com/biobakery/maaslin3/archive/refs/heads/master.tar.gz",
    repos = BiocManager::repositories(),
    dependencies = NA,
    upgrade = "never",
    build_vignettes = FALSE
  )
}