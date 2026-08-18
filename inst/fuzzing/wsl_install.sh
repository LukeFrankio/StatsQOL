#!/bin/bash
# Install qs2 and the qs shim (same approach as Windows), then RcppDeepState

echo "=== Installing qs2 and base deps ==="
Rscript --no-save -e "install.packages(c('remotes','qs2','Rcpp','RcppArmadillo','RInside','data.table','RJSONIO','nc'), repos='https://cloud.r-project.org', Ncpus=4)" 2>&1 | grep -E "^[*]|DONE|Error|error"

echo "=== Building qs shim ==="
# Create a minimal qs package backed by qs2 (mirrors the Windows shim)
QS_DIR=$(Rscript --no-save -e "cat(tempdir())")/qs_shim
mkdir -p "$QS_DIR/R"
cat > "$QS_DIR/DESCRIPTION" <<'EOF'
Package: qs
Title: Compatibility Shim (qs -> qs2)
Version: 0.99.0
Authors@R: person("Shim","Author",role=c("aut","cre"),email="a@b.com")
Imports: qs2
License: MIT + file LICENSE
Encoding: UTF-8
EOF
cat > "$QS_DIR/NAMESPACE" <<'EOF'
importFrom(qs2, qs_save)
importFrom(qs2, qs_read)
export(qsave)
export(qread)
EOF
cat > "$QS_DIR/R/qs.R" <<'EOF'
qsave <- function(x, file, ...) qs2::qs_save(x, file)
qread <- function(file, ...)    qs2::qs_read(file)
EOF
echo "YEAR: 2026\nCOPYRIGHT HOLDER: shim" > "$QS_DIR/LICENSE"
Rscript --no-save -e "install.packages('$QS_DIR', repos=NULL, type='source'); cat('qs shim:', requireNamespace('qs',quietly=TRUE), '\n')"

echo "=== Installing RcppDeepState ==="
Rscript --no-save -e "remotes::install_github('akhikolla/RcppDeepState')" 2>&1 | tail -6

echo "=== Final status ==="
Rscript --no-save -e "cat('qs:', requireNamespace('qs',quietly=TRUE), '\nRcppDeepState:', requireNamespace('RcppDeepState',quietly=TRUE), '\n')"

