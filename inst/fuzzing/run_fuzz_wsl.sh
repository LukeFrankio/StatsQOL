#!/bin/bash
PKG=/mnt/d/DEV/R/StatsQOL
cd "$PKG"

echo "=== Step 1: generate harness files ==="
Rscript --no-save -e "
ns <- asNamespace('RcppDeepState')
# Patch deepstate_create_makefile to fix the bare -I bug
orig <- get('deepstate_create_makefile', envir=ns)
unlockBinding('deepstate_create_makefile', ns)
assign('deepstate_create_makefile', function(...) {
  orig(...)
  # Fix bare -I in every generated Makefile
  mf_dir <- file.path('$PKG/inst/testfiles')
  for (mf in list.files(mf_dir, pattern='Makefile', recursive=TRUE, full.names=TRUE)) {
    lines <- readLines(mf); lines <- gsub(' -I -I', ' -I', lines); writeLines(lines, mf)
  }
}, envir=ns)
lockBinding('deepstate_create_makefile', ns)
RcppDeepState::deepstate_pkg_create('$PKG')
"

echo "=== Step 2: fix Makefile ==="
sed -i 's/ -I -I/ -I/g' "$PKG/inst/testfiles/cpp_sum_of_squares/Makefile"
echo "Makefile after fix:"
grep "clang++" "$PKG/inst/testfiles/cpp_sum_of_squares/Makefile" | head -2

echo "=== Step 3: compile ==="
cd "$PKG/inst/testfiles/cpp_sum_of_squares"
rm -f *.o
make

echo "=== Step 4: run ==="
if [ -f "./cpp_sum_of_squares_DeepState_TestHarness" ]; then
  mkdir -p cpp_sum_of_squares_output inputs
  ./cpp_sum_of_squares_DeepState_TestHarness --seed=42 --timeout=30 --fuzz \
    --fuzz_save_passing --output_test_dir ./cpp_sum_of_squares_output 2>&1
  echo "=== DONE — inputs saved: $(ls inputs/ 2>/dev/null | wc -l) files ==="
else
  echo "COMPILE FAILED"
  exit 1
fi
