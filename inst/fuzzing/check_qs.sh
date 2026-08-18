#!/bin/bash
Rscript --no-save -e "install.packages('https://cran.r-project.org/src/contrib/Archive/qs/qs_0.26.3.tar.gz', repos=NULL, type='source')" 2>&1 | grep -iE "error|fatal|undefined" | head -15
