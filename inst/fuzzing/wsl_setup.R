options(repos = "https://cloud.r-project.org")
# Install qs from CRAN archive (package removed in newer R versions)
install.packages("https://cran.r-project.org/src/contrib/Archive/qs/qs_0.26.3.tar.gz",
                 repos = NULL, type = "source")
# Install remaining dependencies
install.packages(c("remotes", "Rcpp", "RcppArmadillo", "RInside",
                   "data.table", "RJSONIO", "nc"),
                 Ncpus = max(1L, parallel::detectCores() - 1L))
remotes::install_github("akhikolla/RcppDeepState")
cat("RcppDeepState installed:", requireNamespace("RcppDeepState", quietly=TRUE), "\n")
