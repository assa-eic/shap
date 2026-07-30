packages <- c("shiny", "bslib", "DT", "ggplot2", "dplyr", "scales", "rlang")
missing <- packages[!packages %in% rownames(installed.packages())]
if (length(missing)) install.packages(missing, repos = "https://cloud.r-project.org")
