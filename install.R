pkgs <- c(
  "tidyverse",
  "httr",
  "data.table",
  "magrittr",
  "ggridges",
  "lubridate",
  "janitor",
  "viridis",
  "scales",
  "shiny",
  "hrbrthemes",
  "ggrepel",
  "gt",
  "quantmod"
)

installed <- rownames(installed.packages())
missing <- setdiff(pkgs, installed)

if (length(missing) > 0) {
  message("Installing missing R packages: ", paste(missing, collapse = ", "))
  install.packages(
    missing,
    repos = "https://cloud.r-project.org",
    Ncpus = max(1L, parallel::detectCores(logical = TRUE) - 1L)
  )
}

still_missing <- setdiff(pkgs, rownames(installed.packages()))
if (length(still_missing) > 0) {
  stop("Failed to install R packages: ", paste(still_missing, collapse = ", "))
}
