# C++ Sanitizer Testing for statsQOL

## Quick Start (Windows — uses Rtools clang++)

```powershell
# 1. Copy the sanitizer Makevars to the user R config directory
Copy-Item inst/sanitizers/Makevars.san "$env:USERPROFILE\.R\Makevars.win"

# 2. Set sanitizer options (suppress leak detection inside R's allocator)
$env:ASAN_OPTIONS  = "detect_leaks=0:halt_on_error=0"
$env:UBSAN_OPTIONS = "print_stacktrace=1"
$env:PATH = "D:\Installed Programs\clang-llvm\bin;" + $env:PATH

# 3. Rebuild and test
Rscript -e "devtools::install(); devtools::test()"

# 4. Restore normal build (remove Makevars.win)
Remove-Item "$env:USERPROFILE\.R\Makevars.win"
```

## Sanitizers Enabled

| Sanitizer | What It Catches |
|---|---|
| **ASan** (Address) | Heap buffer overflows, use-after-free, stack buffer overflows |
| **UBSan** (Undefined Behaviour) | Integer overflow, null dereference, misaligned access |

**MSan** (Memory — uninitialised reads) requires an MSan-instrumented libc and
is not practical on Windows without a full LLVM sysroot. Use WSL Ubuntu for MSan:

```bash
# WSL Ubuntu MSan setup
apt install clang llvm
export CC=clang  CXX=clang++  CFLAGS="-fsanitize=memory"  CXXFLAGS="-fsanitize=memory"
R CMD INSTALL --preclean /mnt/d/DEV/R/StatsQOL
Rscript -e "devtools::test()"
```

## C++ Mutation Testing with MULL (via WSL)

```bash
# WSL Ubuntu — install MULL
apt install mull

# Compile statsQOL.cpp to LLVM bitcode
clang++ -emit-llvm -c -std=c++17 \
  -I$(Rscript --no-save -e "cat(R.home('include'))") \
  -I$(Rscript --no-save -e "cat(system.file('include',package='Rcpp'))") \
  src/statsQOL.cpp -o /tmp/statsQOL.bc

# Run MULL mutation testing
mull-runner --test-framework=custom /tmp/statsQOL.bc
```

MULL is the recommended C++ mutation testing tool:
- Works at the LLVM IR level (language-agnostic mutations)
- No source-code modifications required
- Integrates with sanitizers
- Alternative: `dextool mutate` (source-based, more configuration required)
