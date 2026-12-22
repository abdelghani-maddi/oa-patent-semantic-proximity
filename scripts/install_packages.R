# Install required R packages.
packages <- c("tidyverse", "fs", "glue", "fixest", "httr2", "jsonlite", "scales")
missing <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) install.packages(missing, repos = "https://cloud.r-project.org")
