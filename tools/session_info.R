# Records the R and package versions used for the thesis analyses.
# Run from the top folder: Rscript tools/session_info.R
# Writes SESSION_INFO.txt beside the README.

pkgs <- c(
  "tidyverse", "dplyr", "readr", "ggplot2", "tidyr", "purrr", "tibble",
  "stringr", "forcats", "data.table", "arrow", "broom", "sandwich", "lme4",
  "performance", "patchwork", "cowplot", "readxl", "writexl", "ggrepel",
  "xml2", "e1071", "gtable", "psych", "ragg", "scales", "see",
  "stringi", "systemfonts", "zoo"
)

lines <- c(
  paste("Written:", format(Sys.time(), "%Y-%m-%d %H:%M %Z")),
  R.version.string,
  paste("Platform:", R.version$platform),
  "",
  "Packages:"
)
for (p in pkgs) {
  v <- tryCatch(as.character(utils::packageVersion(p)), error = function(e) "not installed")
  lines <- c(lines, sprintf("  %-12s %s", p, v))
}
py <- tryCatch(system("python3 --version", intern = TRUE), error = function(e) "python3 not found")
lines <- c(lines, "", paste("Python:", py))
writeLines(lines, "SESSION_INFO.txt")
message("Wrote SESSION_INFO.txt")
