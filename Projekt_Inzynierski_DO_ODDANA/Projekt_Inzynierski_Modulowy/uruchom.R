# Wejście CLI: Rscript uruchom.R [oblicz|render|raport|status|testy] [numer|wszystkie]
# Uruchamiaj z katalogu głównego projektu. W RStudio można uruchomić source('uruchom.R')
# po ustawieniu katalogu projektu jako aktywnego.
if (!file.exists(file.path("R","01_cache.R"))) {
  stop("Uruchom polecenie z katalogu głównego projektu.")
}
source(file.path("R","01_cache.R"))
args <- commandArgs(trailingOnly=TRUE)
if (!length(args)) args <- c("status")
tryb <- args[1L]
cel <- if (length(args)>1L) args[2L] else "wszystkie"
rozpoznaj <- function(x) {
  if (x == "wszystkie") return(projekt_etapy)
  if (grepl("^[0-9]+$", x)) {
    nr <- as.integer(x)
    if (!is.na(nr)) {
      etap <- projekt_etapy[startsWith(projekt_etapy, sprintf("%02d_", nr))]
      if (length(etap) == 1L) return(etap)
    }
  }
  if (x %in% projekt_etapy) return(x)
  stop("Nieznany etap: ",x)
}
if (tryb == "oblicz") {
  for (etap in rozpoznaj(cel)) {
    if (identical(cel,"wszystkie")) projekt_oblicz_pojedynczy(etap)
    else projekt_oblicz_etap(etap)
  }
} else if (tryb == "render") {
  if (!requireNamespace("rmarkdown", quietly=TRUE)) stop("Zainstaluj rmarkdown.")
  sekcje <- if (cel %in% c("0", "00", "00_wstep")) {
    "00_wstep"
  } else if (identical(cel, "wszystkie")) {
    c("00_wstep", rozpoznaj(cel))
  } else {
    rozpoznaj(cel)
  }
  for (etap in sekcje) {
    if (etap != "00_wstep") {
      if (identical(cel,"wszystkie")) projekt_oblicz_pojedynczy(etap)
      else projekt_oblicz_etap(etap)
    }
    plik <- file.path("sekcje",paste0(etap,".Rmd"))
    message("[RENDER] ",plik)
    rmarkdown::render(plik, output_dir=file.path(getwd(),"wyniki"),
      knit_root_dir=getwd(), envir=new.env(parent=globalenv()), quiet=FALSE)
  }
} else if (tryb == "raport") {
  if (!requireNamespace("rmarkdown", quietly=TRUE)) stop("Zainstaluj rmarkdown.")
  for (etap in projekt_etapy) projekt_oblicz_pojedynczy(etap)
  rmarkdown::render("raport_glowny.Rmd", output_dir=file.path(getwd(),"wyniki"),
    knit_root_dir=getwd(), envir=new.env(parent=globalenv()), quiet=FALSE)
} else if (tryb == "status") {
  for (etap in projekt_etapy) {
    plik <- projekt_sciezka(etap)
    if (!file.exists(plik)) {
      message("[BRAK] ",etap)
    } else {
      podpis <- tryCatch(projekt_podpis(etap),error=function(e) NA_character_)
      stary <- projekt_aktualny_podpis(etap)
      message(if (identical(podpis,stary)) "[AKTUALNY] " else "[DO PRZELICZENIA] ",etap)
    }
  }
} else if (tryb == "testy") {
  source("R/02_testy.R")
} else {
  stop("Użycie: Rscript uruchom.R oblicz|render|raport|status|testy [nr_etapu|nazwa|wszystkie]")
}
