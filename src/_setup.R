## ========================================================================== ##
## Paths, shared by the versions of the analysis -------------------------------
##
## Sourced first by every script of a version folder (e.g. 2026Nov/), with the
## version folder as the working directory:
##     source("../src/_setup.R")
## Inputs are read from data/ and shared code from src/, both at the root of
## the repository, one level up; results are written to the version's output/
## (csv, txt, rds) and figures/ (png).
## ========================================================================== ##

root_dir <- getwd()
data_dir <- file.path(dirname(root_dir), "data")
src_dir  <- file.path(dirname(root_dir), "src")
if (!dir.exists(data_dir))
    stop("shared data folder not found: ", data_dir,
         "; run the scripts from the version folder")
out_dir  <- file.path(root_dir, "output")
fig_dir  <- file.path(root_dir, "figures")
for (d in c(out_dir, fig_dir)) dir.create(d, showWarnings = FALSE)
rm(d)
