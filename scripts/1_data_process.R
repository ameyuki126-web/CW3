#Data processing script for microbiome data analysis

# read species table, metadata, and pollutants and transfer them to numeric matrix
counts <- read.delim(
    "data/species_table.txt",
    row.names = 1,
    check.names = FALSE
)
counts <- as.matrix(counts)
storage.mode(counts) <- "numeric"

meta <- read.delim(
  "data/metadata.txt",
  row.names = 1,
  check.names = FALSE
)

pollutants <- read.delim(
  "data/pollutant.txt",
  row.names = 1,
  check.names = FALSE
)

# Check whether all sample IDs are present
stopifnot(
  setequal(rownames(counts), rownames(meta)),
  setequal(rownames(counts), rownames(pollutants))
)

# Adjust the order of the data
meta <- meta[rownames(counts), , drop = FALSE]
pollutants <- pollutants[rownames(counts), , drop = FALSE]

# Data type conversion and Categorical variable encoding
meta$City <- factor(meta$City, levels = c("Baoding", "Dalian"))
meta$Cutotype <- factor(
  meta$Cutotype,
  levels = c("Cutotype 1", "Cutotype 2")
)
meta$Age <- as.numeric(meta$Age)

# Relative abundance normalization (relative abundance: species count / total counts)
library_size <- rowSums(counts)
stopifnot(all(library_size > 0))
relative <- sweep(counts, 1, library_size, "/")

# Exclude Nicotine and Cotinine (not belong to PAH)
pah_names <- setdiff(names(pollutants), c("Nicotine", "Cotinine"))
pah <- pollutants[, pah_names, drop = FALSE]

# save RDS
saveRDS(
  list(counts = counts, relative = relative, meta = meta, pah = pah),
  "outputs/rds/prepared_data.rds"
)

write.csv(relative, "outputs/relative_abundance.csv")
write.csv(
  data.frame(Sample = rownames(counts), Reads = library_size),
  "outputs/sample_read_counts.csv",
  row.names = FALSE
)

cat("sample count:", nrow(counts), "\n")
cat("column count of species:", ncol(counts), "\n")
cat("PAH count:", ncol(pah), "\n")
print(summary(library_size))