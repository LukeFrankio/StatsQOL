# inst/coverage/generate_coverage.R
# Generates both coverage.xml (Cobertura) and lcov.info (LCOV) for
# Coverage Gutters, plus the HTML report.
# Run via: Rscript inst/coverage/generate_coverage.R

options(
  repos            = "https://cloud.r-project.org",
  covr.gcov        = "D:/rtools45/x86_64-w64-mingw32.static.posix/bin/gcov.exe"
)

cov <- covr::package_coverage()

# ── Cobertura XML (Coverage Gutters understands this natively) ──────────────
covr::to_cobertura(cov, filename = "coverage.xml")
message("coverage.xml written")

# ── LCOV format (lcov.info) — custom writer since covr has no to_lcov() ─────
.write_lcov <- function(cov, filename = "lcov.info") {
  df    <- as.data.frame(cov)
  files <- unique(df[["filename"]])
  lines <- character(0)
  for (f in files) {
    fc <- df[df[["filename"]] == f, ]
    lines <- c(
      lines,
      "TN:",
      paste0("SF:", normalizePath(f, winslash = "/", mustWork = FALSE))
    )
    for (i in seq_len(nrow(fc))) {
      lines <- c(lines, paste0("DA:", fc[i, "first_line"], ",",
                               max(0L, as.integer(fc[i, "value"]))))
    }
    lines <- c(
      lines,
      paste0("LH:", sum(fc[["value"]] > 0L, na.rm = TRUE)),
      paste0("LF:", nrow(fc)),
      "end_of_record"
    )
  }
  writeLines(lines, filename)
  message("lcov.info written (", length(files), " file(s))")
  invisible(filename)
}

.write_lcov(cov)

# ── HTML report ──────────────────────────────────────────────────────────────
covr::report(cov, file = "covr-report.html", browse = TRUE)
message("covr-report.html written")

print(cov)
