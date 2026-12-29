# Download the three source tables, pinned to one commit so results do not change
library(here)

commit <- "2193619c0ebb671b8a3ce495edfbeaa666726e5c"
base_url <- paste0("https://raw.githubusercontent.com/sumitrodatta/",
                   "bball-reference-datasets/", commit, "/Data/")
files <- c(advanced = "Advanced.csv",
           per_game = "Player%20Per%20Game.csv",
           teams    = "Team%20Summaries.csv")

dir.create(here("data", "raw"), recursive = TRUE, showWarnings = FALSE)
for (name in names(files)) {
  dest <- here("data", "raw", paste0(name, ".csv"))
  if (!file.exists(dest)) download.file(paste0(base_url, files[[name]]), dest, mode = "wb")
}
