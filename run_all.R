# ==============================================================================
# run_all.R
# Reproduces all results of the paper from the cleaned data: estimates, tables,
# figures and every number in the text.
#
# How to run it
#   In RStudio:      open this file and click "Source"
#   In a terminal:   Rscript run_all.R
#
# Every script writes its messages to output/logs. If a script stops with an error,
# run_all.R stops as well and shows the message.
# ==============================================================================

# ------------------------------------------------------------------------------
# 1. Find the folder and check that everything is there
# ------------------------------------------------------------------------------

arguments <- commandArgs(FALSE)
script    <- sub("^--file=", "", grep("^--file=", arguments, value = TRUE))
if (length(script) == 1) setwd(dirname(normalizePath(script)))
if (!length(script) && !is.null(sys.frames()[[1]]$ofile)) {
  setwd(dirname(normalizePath(sys.frames()[[1]]$ofile)))
}
if (!file.exists("code/00_settings.R")) stop("Set the working directory to the main folder.")

data_files <- unique(read.csv("data/codebook.csv")$file)
missing    <- data_files[!file.exists(file.path("data", data_files))]
if (length(missing)) stop("Missing data files: ", paste(missing, collapse = ", "))

packages <- c("data.table", "fixest", "ggplot2", "patchwork", "sf")
missing  <- packages[!vapply(packages, requireNamespace, NA, quietly = TRUE)]
if (length(missing)) stop("Please install these packages: ", paste(missing, collapse = ", "))

for (folder in c("output/tables/tex", "output/figures", "output/logs")) {
  dir.create(folder, recursive = TRUE, showWarnings = FALSE)
}

# ------------------------------------------------------------------------------
# 2. Run the scripts one after the other
# ------------------------------------------------------------------------------

SCRIPTS <- c(
  # Results
  "01_wages_and_productivity.R",    # value of a day of a child relative to a man
  "02_value_by_crop.R",             # work and its value by crop, cost of replacement
  "03_labour_demand.R",             # children and hired workers
  "04_school_calendar.R",           # term, holiday and closure 2019/20
  "05_panel_children.R",            # the same children over time
  "06_crop_areas.R",                # schooling in areas with cash crops
  "07_costs.R",                     # value of the work and cost for the child
  "08_transfers.R",                 # loss per household, payment rules, wage subsidy
  "09_bootstrap.R",                 # intervals for the losses and the payment rules
  # Tables and figures
  "10_tables.R",
  "11_figures.R")

rscript <- file.path(R.home("bin"), "Rscript")
start   <- Sys.time()
for (name in SCRIPTS) {
  cat(format(Sys.time(), "%H:%M:%S"), " ", name, "\n", sep = "")
  log_file <- file.path("output/logs", sub("R$", "log", name))
  status   <- system2(rscript, shQuote(file.path("code", name)),
                      stdout = log_file, stderr = log_file)
  if (status != 0) {
    cat(tail(readLines(log_file), 15), sep = "\n")
    stop(name, " stopped with an error. See ", log_file)
  }
}

writeLines(capture.output({
  for (name in packages) suppressPackageStartupMessages(library(name, character.only = TRUE))
  sessionInfo()
}), "output/logs/session_info.txt")
minutes <- round(as.numeric(difftime(Sys.time(), start, units = "mins")), 1)
cat("Finished after", minutes, "minutes. Results: output/tables and output/figures\n")
