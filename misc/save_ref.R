#!/usr/bin/env Rscript

suppressPackageStartupMessages({
  if (!requireNamespace("bibtex", quietly = TRUE)) {
    install.packages("bibtex", repos = "https://cloud.r-project.org")
  }
  library(bibtex)
})

in_bib   <- "tf.bib"
in_keys  <- "citations_used.txt"
out_bib  <- "../ref/tf_sort.bib"

# Read keys (ignore comments/blank lines)
keys_raw <- readLines(in_keys, warn = FALSE, encoding = "UTF-8")
keys <- trimws(keys_raw)
keys <- keys[nzchar(keys)]
keys <- keys[!grepl("^\\s*(//|#|%)", keys)]
keys <- unique(keys)  # keep first occurrence to preserve order

# Load .bib
bib <- tryCatch(
  bibtex::read.bib(in_bib),
  error = function(e) stop("Failed to read ", in_bib, ": ", e$message)
)

bib_keys <- names(bib)

# Report missing keys
missing <- setdiff(keys, bib_keys)
if (length(missing)) {
  message("Keys missing in ", in_bib, " (", length(missing), "):\n  - ",
          paste(missing, collapse = "\n  - "))
}

# Select entries in the order of keys
selected <- do.call(c, lapply(keys, function(k) if (k %in% bib_keys) bib[k] else NULL))

# Write out
if (length(selected) == 0L) {
  stop("No matching entries found. Aborting without writing ", out_bib)
}
bibtex::write.bib(selected, file = out_bib)
message("Wrote ", length(selected), " entries to ", out_bib)