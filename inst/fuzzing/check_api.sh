#!/bin/bash
cd /mnt/d/DEV/R/StatsQOL
Rscript --no-save -e "cat(capture.output(args(RcppDeepState::deepstate_harness_compile_run)), sep='\n')"
