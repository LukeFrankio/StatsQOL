# DeepState Fuzzing Setup for statsQOL

## Status

| Platform | Status |
|---|---|
| Linux / macOS | Fully supported — run `Rscript inst/fuzzing/setup_deepstate.R` |
| Windows (native) | Blocked — DeepState's core header (`DeepState.h`) requires `sys/mman.h` (POSIX `mmap`), which is not available in MinGW/Rtools |
| Windows via WSL | Fully supported — use the **"R: Run Fuzz Tests (WSL)"** VS Code task |

## Running on Linux/macOS

```r
# 1. Install dependencies
pak::pak("akhikolla/RcppDeepState")

# 2. Build DeepState and create harnesses
source("inst/fuzzing/setup_deepstate.R")  # or:
RcppDeepState::deepstate_pkg_create(".")

# 3. Compile and run
RcppDeepState::deepstate_harness_compile_run(".")
```

## Running via WSL (Windows)

```bash
# From PowerShell:
wsl bash -c "cd /mnt/d/DEV/R/StatsQOL && Rscript -e \"RcppDeepState::deepstate_harness_compile_run('.')\""
```

Or use the **"R: Run Fuzz Tests (WSL)"** task in VS Code (`Ctrl+Shift+B`).

## Files

| File | Purpose |
|---|---|
| `deepstate_test.cpp` | Manual DeepState test harness (3 invariants for `cpp_sum_of_squares`) |
| `setup_deepstate.R` | Windows-compatible setup script (downloads + builds DeepState) |
| `../testfiles/cpp_sum_of_squares/` | Auto-generated RcppDeepState harness and Makefile |

## Windows Setup Notes

The `setup_deepstate.R` script:
1. Installs `qs2` (available for R 4.6.1) and the `qs` R-level shim
2. Creates `qs.h` C++ compatibility header in `RcppDeepState/include/`
3. Downloads and builds DeepState from source
4. Generates the fuzzing harness `.cpp` file

The compilation step still fails on Windows due to `sys/mman.h`. WSL provides a complete solution.
