# Shared packages, paths, colors and helper functions
suppressPackageStartupMessages({
  library(dplyr); library(tidyr); library(readr); library(purrr)
  library(tibble); library(forcats); library(ggplot2)
  library(lme4); library(patchwork); library(here)
})

blue     <- "#2E6FD8"
pos_cols <- c(Guard = blue, Forward = "#E0912B", Center = "#1A9E77")
theme_set(theme_minimal())

save_fig <- function(plot, name, width = 8, height = 5) {
  ggsave(here("figures", paste0(name, ".png")), plot,
         width = width, height = height, dpi = 300, bg = "white")
  plot
}

save_table <- function(x, name) {
  write_csv(x, here("tables", paste0(name, ".csv")))
  x
}

var_parts <- function(m) {
  as.data.frame(VarCorr(m)) |>
    select(group = grp, term1 = var1, term2 = var2, variance = vcov, sd_or_corr = sdcor)
}

# Likelihood ratio test between two nested models fit the same way (both ML or both REML)
lrt <- function(small, big) {
  chisq <- 2 * (as.numeric(logLik(big)) - as.numeric(logLik(small)))
  df <- attr(logLik(big), "df") - attr(logLik(small), "df")
  tibble(chisq = chisq, df = df, p_value = pchisq(chisq, df, lower.tail = FALSE))
}

# Load the analysis data, building it first if needed
load_nba <- function() {
  path <- here("data", "processed", "nba_2025.rds")
  if (!file.exists(path)) {
    source(here("R", "01_download_data.R"), local = new.env())
    source(here("R", "02_clean_data.R"), local = new.env())
  }
  readRDS(path)
}
