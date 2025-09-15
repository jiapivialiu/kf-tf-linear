#!/usr/bin/env Rscript
# List citation keys used in LaTeX docs and compare with tf.bib

suppressPackageStartupMessages({
  library(stringr)
  library(tools)
})

# Paths
bib_path <- "tf.bib"
out_list <- "citations_used.txt"
out_report <- "citations_report.txt"

# Read all .tex files under doc/
tex_files <- list.files(doc_dir, pattern = "\\.tex$", recursive = TRUE, full.names = TRUE)
if (length(tex_files) == 0) stop("No .tex files found in doc/")

# Pattern to match \cite variants: \cite, \citep, \citet, \citealp, etc.
cite_rx <- "\\\\cite[a-zA-Z\\*]*\\{([^}]*)\\}"

extract_keys <- function(text) {
  m <- str_match_all(text, cite_rx)
  keys <- unlist(lapply(m, function(mm) mm[, 2]))
  keys <- unlist(str_split(keys, ","))
  keys <- str_trim(keys)
  keys <- keys[nzchar(keys)]
  unique(keys)
}

used_keys <- character(0)
for (f in tex_files) {
  txt <- readLines(f, warn = FALSE, encoding = "UTF-8")
  # Drop comments to avoid catching disabled cites
  txt <- gsub("%.*$", "", txt)
  keys <- extract_keys(txt)
  used_keys <- c(used_keys, keys)
}
used_keys <- sort(unique(used_keys))

# Load bib keys from tf.bib (simple parse of entry headers)
bib_lines <- readLines(bib_path, warn = FALSE, encoding = "UTF-8")
bib_hdr_rx <- "^\\s*@\\w+\\s*\\{\\s*([^,\\s]+)\\s*,"
bib_keys <- str_match(bib_lines, bib_hdr_rx)[, 2]
bib_keys <- sort(unique(bib_keys[!is.na(bib_keys)]))

# Compare sets
missing_in_bib <- setdiff(used_keys, bib_keys)
unused_in_doc <- setdiff(bib_keys, used_keys)

# Write outputs
writeLines(used_keys, out_list)
report <- c(
  sprintf("Total .tex files scanned: %d", length(tex_files)),
  sprintf("Citations used (unique): %d", length(used_keys)),
  "",
  "Used citation keys:",
  paste0("  - ", used_keys),
  "",
  sprintf("Missing in %s: %d", bib_path, length(missing_in_bib)),
  if (length(missing_in_bib)) paste0("  - ", missing_in_bib) else "  (none)",
  "",
  sprintf("Present in %s but unused in docs: %d", bib_path, length(unused_in_doc)),
  if (length(unused_in_doc)) paste0("  - ", unused_in_doc) else "  (none)"
)
writeLines(report, out_report)

cat(sprintf("Wrote %d used citation keys to %s\n", length(used_keys), out_list))
cat(sprintf("Report written to %s\n", out_report))