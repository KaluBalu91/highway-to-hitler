# =============================================================================
# 00_master.R
# Runs the whole replication, from the authors' raw data to every table and
# figure in the report. Set the working directory to the "Problem Set 3 & 4"
# folder (the one containing RepPackage/ and R/) and run this file:
#   setwd("path/to/this/repository")
#   source("R/00_master.R")
# =============================================================================

scripts <- c(
  "R/01_build_dataset.R",    # raw data -> data/H2H_analysis_R.rds
  "R/02_table3_figure5.R",   # Table 1 (paper's Table 3) and Figure 1 (paper's Figure 5)
  "R/03_table5_iv.R",        # Table 2 (paper's Table 5, IV)
  "R/04_figure7.R",          # Figure 2 (paper's Figure 7)
  "R/05_extension_loo.R"     # Table 3 (extension: leave one district out)
)

for (s in scripts) {
  cat("\n=== Running", s, "===\n")
  source(s, local = new.env())   # each script runs in its own environment
}
cat("\nAll scripts finished. Tables and figures are in output/.\n")
