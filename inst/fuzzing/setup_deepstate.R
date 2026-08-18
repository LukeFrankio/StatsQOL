options(repos = "https://cloud.r-project.org")

# Step 1 – locate paths
insts.path    <- normalizePath("~", mustWork = TRUE)
deepstate.path <- file.path(insts.path, ".RcppDeepState")
dir.create(deepstate.path, showWarnings = FALSE)
deepstate.zip  <- file.path(deepstate.path, "deepstate.zip")
cat("Target zip:", deepstate.zip, "\n")

# Step 2 – download (uses Rtools curl)
system2(
  "curl",
  c("-L", "-o", deepstate.zip,
    "https://github.com/trailofbits/deepstate/archive/master.zip")
)
cat("zip exists:", file.exists(deepstate.zip),
    "| size:", file.info(deepstate.zip)[["size"]], "\n")

# Step 3 – extract
unzip(deepstate.zip, exdir = deepstate.path)

master          <- file.path(deepstate.path, "deepstate-master")
deepstate.build <- file.path(master, "build")
dir.create(deepstate.build, showWarnings = FALSE)
cat("Build dir:", deepstate.build, "\n")

# Step 4 – cmake + make using MinGW
old_wd <- getwd()
setwd(deepstate.build)
system2("cmake", c("-G", "MinGW Makefiles", ".."))
system2("make")
setwd(old_wd)

cat("libdeepstate.a:", file.exists(file.path(deepstate.build, "libdeepstate.a")), "\n")

# Step 5 – create harness files
ns <- asNamespace("RcppDeepState")
unlockBinding("deepstate_make_run", ns)
ns[["deepstate_make_run"]] <- function() invisible(NULL)  # already done
lockBinding("deepstate_make_run", ns)

RcppDeepState::deepstate_pkg_create("D:/DEV/R/StatsQOL")
cat("Harness size:",
    file.info("D:/DEV/R/StatsQOL/inst/testfiles/cpp_sum_of_squares/cpp_sum_of_squares_DeepState_TestHarness.cpp")[["size"]],
    "\n")
