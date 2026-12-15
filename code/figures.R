# Called by reproduce.sh after the R and Python analysis steps.
# OpenAI Codex (GPT-6) wrote the ggplot2 code.
options(warn = 2)  # Fail on warnings, including silently dropped plot rows.
dir.create("figures", showWarnings = FALSE)
source("code/prepare_existing.R")
source("code/prepare_effects.R")
source("code/prepare_price.R")
if ("--prepare-only" %in% commandArgs(trailingOnly = TRUE)) quit(status = 0)
source("code/figure_style.R")
source("code/check_marks.R")
source("code/graphics_existing.R")
source("code/graphics_effects.R")
source("code/graphics_price.R")
