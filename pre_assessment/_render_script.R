library(here)
library(sa4ss)

dir <- here("pre_assessment")
setwd(dir)

Sys.setenv(
  RSTUDIO_PANDOC =
    "C:/Program Files/RStudio/resources/app/bin/quarto/bin/tools"
)

rmarkdown::render("index.Rmd")

