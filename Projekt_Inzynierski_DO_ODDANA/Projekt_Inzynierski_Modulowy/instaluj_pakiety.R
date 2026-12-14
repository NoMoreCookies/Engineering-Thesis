# Jednorazowa instalacja wymaganych pakietów ze zwykłego CRAN.
# Uruchom: Rscript instaluj_pakiety.R
pakiety <- c(
  "rmarkdown", "knitr", "kableExtra", "dplyr", "tidyr", "tibble", "readr",
  "ggplot2", "patchwork", "tsibble", "fable", "fabletools", "feasts", "forecast",
  "corpcor", "stringr", "scales"
)
brak <- setdiff(pakiety, rownames(installed.packages()))
if (length(brak) > 0L) {
  message("Instaluję: ", paste(brak, collapse=", "))
  install.packages(brak, repos="https://cloud.r-project.org")
} else {
  message("Wszystkie pakiety R są dostępne.")
}
message("Dla PDF osobno potrzebujesz XeLaTeX i czcionki EB Garamond.")
