#!/usr/bin/env Rscript
# Fix silent PBT skipping: inject skip_if_not_installed() after each
# `if (requireNamespace("pkg", quietly = TRUE)) {` opener.
dir <- "tests/testthat"
files <- list.files(dir, pattern = "\\.R$", full.names = TRUE)
pattern <- 'if \\(requireNamespace\\("(hedgehog|quickcheck|fuzzr)", quietly = TRUE\\)\\) \\{'

for (f in files) {
  txt <- readLines(f, warn = FALSE)
  changed <- FALSE
  result <- character(0)
  i <- 1L
  while (i <= length(txt)) {
    line <- txt[i]
    m <- regmatches(line, regexpr(pattern, line, perl = TRUE))
    if (length(m) > 0L) {
      # Extract package name
      pkg <- sub('.*"(hedgehog|quickcheck|fuzzr)".*', "\\1", line, perl = TRUE)
      # Check if next line already has skip_if_not_installed
      next_line <- if (i < length(txt)) txt[i + 1L] else ""
      if (!grepl("skip_if_not_installed", next_line)) {
        indent <- gsub("^( *).*", "\\1", line) # match indentation of the if line
        result <- c(
          result, line,
          paste0(indent, "  skip_if_not_installed(\"", pkg, "\")")
        )
        changed <- TRUE
      } else {
        result <- c(result, line)
      }
    } else {
      result <- c(result, line)
    }
    i <- i + 1L
  }
  if (changed) {
    writeLines(result, f)
    cat("Updated:", basename(f), "\n")
  }
}
cat("Done\n")
