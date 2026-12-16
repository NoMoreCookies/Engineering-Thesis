# Narzędzia cache (RDS) dla projektu modułowego.
# Skrypty źródłowe i cache są w korzeniu projektu (używaj Rscript uruchom.R).
projekt_etapy <- c("01_dane", "02_eda", "03_boxcox", "04_prognozy_bazowe",
                   "05_uzgadnianie", "07_rolling_origin")

projekt_root <- function() {
  dirs <- c(".", "..", "../..", "../../..")
  found <- dirs[file.exists(file.path(dirs, "R", "01_cache.R")) &
                file.exists(file.path(dirs, "referencja", "raport_oryginalny.Rmd"))]
  if (length(found) == 0L) stop("Nie znaleziono katalogu projektu. Uruchom z jego katalogu lub sekcje/.")
  normalizePath(found[1L], winslash = "/", mustWork = TRUE)
}

projekt_sciezka <- function(etap) {
  if (!etap %in% projekt_etapy) stop("Nieznany etap: ", etap)
  file.path(projekt_root(), "cache", paste0(etap, ".rds"))
}

projekt_meta <- function(etap) {
  file.path(projekt_root(), "cache", paste0(etap, ".meta.rds"))
}

projekt_aktualny_podpis <- function(etap) {
  # Mały plik metadanych bez odczytywania całego modelu.
  meta <- projekt_meta(etap)
  if (file.exists(meta)) {
    return(tryCatch(readRDS(meta)$podpis, error = function(e) NA_character_))
  }
  stary <- projekt_sciezka(etap)
  if (!file.exists(stary)) return(NA_character_)
  tryCatch(readRDS(stary)$podpis, error = function(e) NA_character_)
}

# Odtwarzamy definicje, ale nie wykonujemy obliczeń ani kodu zapisującego okna RO.
projekt_wczytaj_funkcje <- function(plik, envir) {
  for (wyrazenie in parse(plik, encoding = "UTF-8")) {
    if (is.call(wyrazenie) && identical(wyrazenie[[1L]], as.name("<-")) &&
        is.call(wyrazenie[[3L]]) && identical(wyrazenie[[3L]][[1L]], as.name("function"))) {
      eval(wyrazenie, envir)
    }
  }
}

projekt_wczytaj_etap <- function(etap, envir = parent.frame()) {
  plik <- projekt_sciezka(etap)
  if (!file.exists(plik)) {
    stop("Brak cache etapu ", etap, ". Uruchom: Rscript uruchom.R oblicz ", etap)
  }
  wynik <- readRDS(plik)
  if (!identical(wynik$etap, etap) || !is.list(wynik$obiekty)) {
    stop("Niepoprawny RDS: ", plik)
  }
  # RDS dostarcza dane, a funkcje pochodzą z bieżących plików projektu.
  # Starsze RDS zawierają też funkcje ze zserializowanymi środowiskami; pomijamy je.
  # `params` zawsze pochodzi z R/parametry.R, nie z cache ani YAML.
  obiekty <- Filter(function(x) !is.function(x), wynik$obiekty)
  obiekty[["params"]] <- NULL
  list2env(obiekty, envir = envir)
  root <- projekt_root()
  projekt_wczytaj_funkcje(file.path(root, "R", "00_wspolne.R"), envir)
  # Styl pochodzi ze źródeł, także przy korzystaniu ze starszych wyników RDS.
  envir$wyglad <- envir$ustawienia_wygladu()
  for (poprzedni in projekt_etapy[seq_len(match(etap, projekt_etapy))]) {
    projekt_wczytaj_funkcje(file.path(root, "obliczenia", paste0(poprzedni, ".R")), envir)
  }
  invisible(wynik$metadane)
}

projekt_podpis <- function(etap) {
  stopifnot(etap %in% projekt_etapy)
  root <- projekt_root()
  pliki <- c(file.path(root,"R","parametry.R"),
             file.path(root,"R","00_wspolne.R"),
             file.path(root,"R","01_cache.R"),
             file.path(root,"obliczenia",paste0(etap,".R")))
  idx <- match(etap, projekt_etapy)
  if (idx > 1L) pliki <- c(pliki, projekt_sciezka(projekt_etapy[idx-1L]))
  if (idx == 1L) {
    dane <- dget(file.path(root,"R","parametry.R"))$plik_danych
    if (!grepl("^(/|[[:alpha:]]:)", dane)) dane <- file.path(root, dane)
    if (!file.exists(dane)) {
      stop("Nie znaleziono danych źródłowych: ", dane, ". Skopiuj CSV do DANE/.")
    }
    pliki <- c(pliki, dane)
  }
  brak <- pliki[!file.exists(pliki)]
  if (length(brak)) stop("Brak plików wejściowych: ", paste(brak, collapse=", "))
  # Samo połączenie nazw i hashy ma deterministyczną postać.
  paste(paste(basename(pliki), unname(tools::md5sum(pliki)), sep="="), collapse="|")
}

projekt_oblicz_etap <- function(etap, wymus = FALSE) {
  idx <- match(etap, projekt_etapy)
  if (is.na(idx)) stop("Nieznany etap: ", etap)
  # Najpierw sprawdź aktualność wszystkich poprzedników.
  if (idx > 1L) {
    for (poprzedni in projekt_etapy[seq_len(idx-1L)]) {
      projekt_oblicz_pojedynczy(poprzedni, wymus = FALSE)
    }
  }
  projekt_oblicz_pojedynczy(etap, wymus = wymus)
}

projekt_oblicz_pojedynczy <- function(etap, wymus = FALSE) {
  root <- projekt_root()
  podpis <- projekt_podpis(etap)
  plik <- projekt_sciezka(etap)
  if (file.exists(plik) && !isTRUE(wymus) &&
      identical(projekt_aktualny_podpis(etap), podpis)) {
    message("[CACHE] ", etap, " — bez przeliczania")
    return(invisible(FALSE))
  }
  message("[LICZENIE] ", etap)
  # Każdy etap uruchamiamy w osobnym, czystym środowisku.
  e <- new.env(parent = globalenv())
  e$params <- dget(file.path(root,"R","parametry.R"))
  sys.source(file.path(root,"R","00_wspolne.R"), envir=e, keep.source=TRUE)
  idx <- match(etap, projekt_etapy)
  if (idx > 1L) projekt_wczytaj_etap(projekt_etapy[idx-1L],envir=e)
  e$.etap_podpis <- podpis
  sys.source(file.path(root,"obliczenia",paste0(etap,".R")), envir=e, keep.source=TRUE)
  # Zachowujemy klasy danych i modeli. Funkcje odtwarzamy ze źródeł podczas odczytu.
  nazwy <- setdiff(ls(e, all.names=TRUE), c(".etap_podpis", "params"))
  obiekty <- Filter(function(x) !is.function(x), mget(nazwy, envir=e, inherits=FALSE))
  wynik <- list(etap=etap, podpis=podpis, metadane=list(
    zapisano=Sys.time(), r=R.version.string, pakiety=.packages(),
    etap=etap, zrodlo="RDS: wyniki po obliczeniu etapu"
  ), obiekty=obiekty)
  dir.create(dirname(plik),recursive=TRUE,showWarnings=FALSE)
  tmp <- tempfile(tmpdir=dirname(plik),fileext=".rds")
  saveRDS(wynik,tmp,compress="gzip")
  if (file.exists(plik)) unlink(plik)
  if (!file.rename(tmp,plik)) stop("Nie udało się zapisać cache: ", plik)
  # Metadane aktualności odczytujemy bez rozpakowywania obiektów modeli.
  meta_tmp <- tempfile(tmpdir=dirname(plik),fileext=".rds")
  saveRDS(list(podpis=podpis,etap=etap),meta_tmp)
  meta_plik <- projekt_meta(etap)
  if (file.exists(meta_plik)) unlink(meta_plik)
  if (!file.rename(meta_tmp,meta_plik)) stop("Nie udało się zapisać metadanych: ", meta_plik)
  message("[ZAPIS] ", plik)
  invisible(TRUE)
}
