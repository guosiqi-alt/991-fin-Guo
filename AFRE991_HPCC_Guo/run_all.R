# SNAP online purchasing and grocery purchases, 2018–2021
# Enter the full path to the folder with the five NielsenIQ .tgz files.
raw_dir <- ""

if (!nzchar(trimws(raw_dir)) || !dir.exists(raw_dir)) {
  stop("Enter the NielsenIQ folder path in raw_dir on line 3 and save run_all.R.")
}
raw_dir <- normalizePath(raw_dir, mustWork = TRUE)

# Source supplies the script path. For line-by-line runs, use the saved
# file open in RStudio. In the Terminal, Rscript supplies the --file argument.
# Look for the most recent source() call, even inside another function.
script <- NULL
for (frame in rev(sys.frames())) {
  if (!is.null(frame$ofile) && basename(frame$ofile) == "run_all.R") {
    script <- frame$ofile
    break
  }
}
if (is.null(script) && interactive() && requireNamespace("rstudioapi", quietly = TRUE) &&
    rstudioapi::isAvailable()) {
  script <- rstudioapi::getSourceEditorContext()$path
}
if (is.null(script) && !interactive()) {
  arg <- grep("^--file=", commandArgs(), value = TRUE)
  script <- gsub("~+~", " ", sub("^--file=", "", arg), fixed = TRUE)
}
if (length(script) == 1L && basename(script) == "run_all.R") {
  setwd(dirname(normalizePath(script)))
}

# All inputs other than the five archives are relative to this folder.
base_dir <- getwd()
if (!file.exists("scripts/01_clean.R")) {
  stop("Set the working directory to the folder containing run_all.R, scripts and data.")
}

# Check the five filenames before installing packages or reading purchases.
inputs <- c("Master_Files2004-2020.tgz", paste0("Consumer_Panel_Data_", 2018:2021, ".tgz"))
missing_files <- inputs[file.access(file.path(raw_dir, inputs), 4) != 0]
if (length(missing_files)) stop("Missing or unreadable in raw_dir: ", paste(missing_files, collapse = ", "))

# Use the MSU R 4.3.2 bundle and a library inside this submission.
# Personal packages compiled on a different HPCC node may fail to load.
lib <- file.path(base_dir, "R_library", "msu43")
dir.create(lib, recursive = TRUE, showWarnings = FALSE, mode = "0700")
if (file.access(lib, 2) != 0) stop("Unzip the submission in a writable scratch folder.")
.libPaths(c(lib, .Library.site, .Library))
Sys.setenv(R_LIBS_USER = lib, R_LIBS = "", R_MAKEVARS_USER = "/dev/null",
           OPENBLAS_NUM_THREADS = 1, OMP_NUM_THREADS = 1, MKL_NUM_THREADS = 1)

# DRDID needs Rcpp 1.0.12 or later. Some HPCC nodes have 1.0.11.
# Install dependencies first and reuse these versions on later runs.
versions <- c(Rcpp = "1.0.14", BMisc = "1.4.8", fastglm = "0.0.4",
              DRDID = "1.2.2", did = "2.1.2")
for (pkg in names(versions)) {
  version <- versions[[pkg]]
  if (length(find.package(pkg, lib.loc = lib, quiet = TRUE)) &&
      packageVersion(pkg, lib.loc = lib) == version) next
  message("Installing ", pkg, " ", version)
  filename <- paste0(pkg, "_", version, ".tar.gz")
  url <- paste0("https://cloud.r-project.org/src/contrib/Archive/", pkg, "/", filename)
  archive <- file.path(tempdir(), filename)
  download.file(url, archive, mode = "wb", quiet = TRUE)
  install.packages(archive, repos = NULL, type = "source", lib = lib)
  if (!length(find.package(pkg, lib.loc = lib, quiet = TRUE)) ||
      packageVersion(pkg, lib.loc = lib) != version) stop("Could not install ", pkg)
}

# Use tidyverse to put the files together, DRDID and did for the regressions,
# cowplot to combine graphs and htmltools to format the tables.
library(tidyverse)
library(did)
library(DRDID)
library(cowplot)
library(htmltools)

# The outer loop picks replication or extension. The inner loop makes
# tables, figures and details under each one.
for (stage in c("replication", "extension")) {
  for (folder in c("tables", "figures", "details")) {
    dir.create(file.path("output", stage, folder), recursive = TRUE, showWarnings = FALSE)
  }
}

# 1. Clean the NielsenIQ records and build the monthly panel ------------------
# source() runs the files in order in the same R session. Once df is ready,
# the next two scripts can use it directly.
source("scripts/01_clean.R")


# 2. Replicate Kuan et al. (2025), Tables 1–2 and Figure 1 -------------------
# Keep the results in replication. The extension uses these estimates again.
source("scripts/02_replication.R")


# 3. Compare USDA targets and evaluate the new dietary measures ---------------
# The new measures go in extension so the dollar amounts in df stay intact.
source("scripts/03_extension.R")

message("Tables and figures saved in ", normalizePath("output"))
