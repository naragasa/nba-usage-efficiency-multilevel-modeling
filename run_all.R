# Rebuild everything: data, analysis, figures and tables
# Run from the project root. Needs the Quarto command line tool.
source("R/01_download_data.R")
source("R/02_clean_data.R")
status <- system("quarto render")
stopifnot(status == 0)
