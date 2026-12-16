# Rscript R/testy_refaktoryzacji.R [kopia_sprzed_zmian] [--modele]
# Porównanie korzysta z rzeczywistych danych i funkcji zachowanych w starym RDS.
# Opcjonalna kopia źródeł pozwala powtórzyć porównanie po odświeżeniu cache.
invisible(Sys.setlocale("LC_ALL", "Polish_Poland.utf8"))
source("R/01_cache.R", encoding = "UTF-8")
args <- commandArgs(trailingOnly = TRUE)
sciezki <- setdiff(args, "--modele")
kopia <- if (length(sciezki)) sciezki[1L] else NULL

stan <- readRDS("cache/07_rolling_origin.rds")$obiekty
przed <- new.env(parent = globalenv())
invisible(list2env(stan[setdiff(names(stan), "params")], przed))
przed$params <- dget("R/parametry.R")
if (!is.null(kopia)) {
  sys.source(file.path(kopia, "R", "00_wspolne.R"), przed)
  for (plik in projekt_etapy) {
    projekt_wczytaj_funkcje(file.path(kopia, "obliczenia", paste0(plik, ".R")), przed)
  }
}
if (!is.function(przed$tabela_praca)) {
  stop("Cache nie zawiera starego kodu. Podaj katalog kopii źródeł sprzed zmian.")
}

po <- new.env(parent = globalenv())
po$params <- dget("R/parametry.R")
sys.source("R/00_wspolne.R", po)
projekt_wczytaj_etap("07_rolling_origin", po)
stopifnot(identical(environment(po$tabela_praca), po))

porownaj <- function(a, b, opis) {
  zgodne <- all.equal(a, b, tolerance = 1e-12, check.attributes = TRUE)
  if (!isTRUE(zgodne)) stop(opis, ": ", paste(zgodne, collapse = "; "))
}
porownaj_wykres <- function(a, b, opis) {
  a <- ggplot2::ggplot_build(a)
  b <- ggplot2::ggplot_build(b)
  porownaj(length(a$data), length(b$data), paste(opis, "warstwy"))
  for (i in seq_along(a$data)) {
    porownaj(a$data[[i]][sort(names(a$data[[i]]))],
             b$data[[i]][sort(names(b$data[[i]]))], paste(opis, "warstwa", i))
  }
  porownaj(a$layout$layout, b$layout$layout, paste(opis, "panele"))
  osie <- function(g) lapply(g$layout$panel_params, function(p) {
    list(x = p$x.range, y = p$y.range,
      podpisy_x = p$x$get_labels(), podpisy_y = p$y$get_labels())
  })
  porownaj(osie(a), osie(b), paste(opis, "osie"))
}

# Te same dane i ustawienia co w siedmiu parach wykresów EDA.
knitr::opts_knit$set(rmarkdown.pandoc.to = NULL)
for (nazwa in c("Ogółem", "Grupa 1", "Grupa 2", "Podatki od osób fizycznych",
                "Ubezpieczenia i emerytury", "Podatki od przedsiębiorstw", "Cła")) {
  id <- po$wezly$id_wezla[po$wezly$wezel == nazwa]
  stare_argumenty <- if ("kolumny" %in% names(formals(przed$wykres_szeregow))) {
    list(kolumny = 1L, wiersze = 1L, skale = "fixed")
  } else list()
  porownaj_wykres(
    do.call(przed$wykres_szeregow, c(list(dane = przed$historia, id_wezlow = id,
      data_walidacji = przed$pierwszy_miesiac_walidacji, rozmiar_czcionki = 9), stare_argumenty)),
    po$wykres_szeregow(po$historia, id, po$pierwszy_miesiac_walidacji), paste(nazwa, "historia"))
  porownaj_wykres(
    do.call(przed$wykres_sezonowosci, c(list(dane = przed$sezony, id_wezlow = id,
      rozmiar_czcionki = 9), stare_argumenty)),
    po$wykres_sezonowosci(po$sezony, id), paste(nazwa, "sezonowość"))
}
porownaj_wykres(przed$wykres_kolowy(przed$udzialy, "Udziały", kolory = przed$paleta,
    szerokosc = 7, wysokosc = 4.8),
  po$wykres_kolowy(po$udzialy, "Udziały", kolory = po$paleta), "Pierścień")

# Tryby wyróżniania używane przez raport, w tym remisy modeli naiwnych.
dane_tabeli <- po$uzg2_podsumowanie |>
  dplyr::select(rodzina, metoda, MASE, RMSSE)
for (format in c("html", "latex")) {
  knitr::opts_knit$set(rmarkdown.pandoc.to = format)
  for (tryb in c("brak", "kolumny", "wiersze")) {
    for (kolumny in list(NULL, c("MASE", "RMSSE"), 3:4)) {
      argumenty <- list(dane = dane_tabeli, podpis = "Błędy prognoz",
        wyroznienie = tryb, kolumny_oceny = kolumny, miejsca_dz = c(0, 0, 3, 3))
      porownaj(as.character(do.call(przed$tabela_praca, argumenty)),
        as.character(do.call(po$tabela_praca, argumenty)), paste("Tabela", format, tryb))
    }
  }
}
knitr::opts_knit$set(rmarkdown.pandoc.to = NULL)
message("Prezentacja: 15 wykresów oraz tabele HTML/LaTeX: PASS")

# Import i EDA wykonujemy od nowa, bez odtwarzania funkcji z cache.
dane <- new.env(parent = globalenv())
dane$params <- dget("R/parametry.R")
sys.source("R/00_wspolne.R", dane)
sys.source("obliczenia/01_dane.R", dane)
for (n in c("pozycje", "skladniki", "dane_ts", "wezly", "trening", "walidacja")) {
  porownaj(stan[[n]], dane[[n]], paste("Import", n))
}
sys.source("obliczenia/02_eda.R", dane)
for (n in c("udzialy", "historia", "sezony", "wezly_schemat", "grupy_schemat")) {
  porownaj(stan[[n]], dane[[n]], paste("EDA", n))
}
message("Import, agregacja, podział chronologiczny i EDA: PASS")

# Sprawdzamy nowy zapis i odczyt na kopii minimalnego projektu w katalogu Rtmp.
# Prawdziwe cache projektu pozostają nietknięte.
katalog_cache <- tempfile("test-cache-")
for (folder in c("R", "obliczenia", "DANE", "cache")) {
  dir.create(file.path(katalog_cache, folder), recursive = TRUE, showWarnings = FALSE)
}
for (plik in c("R/00_wspolne.R", "R/01_cache.R", "R/parametry.R",
                "obliczenia/01_dane.R", "DANE/DANE_FINANSOWE.csv")) {
  stopifnot(file.copy(plik, file.path(katalog_cache, plik)))
}
api_cache <- new.env(parent = globalenv())
sys.source("R/01_cache.R", api_cache)
api_cache$projekt_root <- function() katalog_cache
api_cache$projekt_oblicz_pojedynczy("01_dane")
zapis <- readRDS(file.path(katalog_cache, "cache/01_dane.rds"))
stopifnot(!any(vapply(zapis$obiekty, is.function, logical(1))))
odczyt <- new.env(parent = globalenv())
api_cache$projekt_wczytaj_etap("01_dane", odczyt)
porownaj(dane$trening, odczyt$trening, "Nowy cache")
stopifnot(identical(environment(odczyt$z_panelami), odczyt))
message("Nowy zapis RDS i odczyt aktualnych funkcji: PASS")

# Odczyt cache wczytał bieżące definicje; nie estymowaliśmy ponownie modeli.
porownaj(przed$macierz_sumujaca(przed$uzg2_meta), po$macierz_sumujaca(po$uzg2_meta), "Macierz S")
historia <- stan$uzg2_trening |>
  dplyr::group_by(id_wezla) |>
  dplyr::summarise(suma = sum(mld_usd), .groups = "drop")
historia <- historia$suma[match(po$uzg2_meta$id_wezla, historia$id_wezla)]
for (rodzina in po$uzg2_rodziny) {
  E <- przed$macierz_reszt(model = if (rodzina == "MIX") NULL else rodzina,
    wybrane = if (rodzina == "MIX") przed$uzg2_wybrane else NULL)
  porownaj(E, po$macierz_reszt(model = if (rodzina == "MIX") NULL else rodzina,
    wybrane = if (rodzina == "MIX") po$uzg2_wybrane else NULL), paste(rodzina, "reszty"))
  porownaj(przed$macierze_wag(E, przed$uzg2_S), po$macierze_wag(E, po$uzg2_S), paste(rodzina, "wagi"))
  daty <- unique(stan$uzg2_prognozy$data)
  for (k in seq_along(daty)) {
    termin <- daty[k]
    baza <- stan$uzg2_prognozy |>
      dplyr::filter(rodzina == .env$rodzina, metoda == "BASE", data == termin)
    y <- baza$prognoza[match(po$uzg2_meta$id_wezla, baza$id_wezla)]
    for (metoda in setdiff(po$uzg2_metody, "BASE")) {
      wynik <- if (metoda %in% c("BU", "TD-H", "TD-P", "MO-H", "MO-P")) {
        po$uzgodnij_proporcjami(y, historia, po$uzg2_meta, metoda)$prognoza
      } else po$projekcja_mint(y, po$uzg2_S, po$uzg2_wagi[[rodzina]][[metoda]])
      zapis <- stan$uzg2_prognozy |>
        dplyr::filter(rodzina == .env$rodzina, metoda == .env$metoda, data == termin)
      porownaj(zapis$prognoza[match(po$uzg2_meta$id_wezla, zapis$id_wezla)],
        wynik, paste(rodzina, metoda, termin))
    }
  }
}
message("Macierze wag i wszystkie uzgodnienia końcowego testu: PASS")

for (n in unique(c(48L, 60L, 72L, po$rolling_punkty, length(po$daty_trening)))) {
  proba <- po$bc_trening |> dplyr::filter(data %in% head(po$daty_trening, n))
  porownaj(przed$bc_przygotuj(proba), po$bc_przygotuj(proba), paste("Box-Cox, trening", n))
  porownaj(przed$rolling_mianowniki(proba), po$rolling_mianowniki(proba), paste("MASE/RMSSE", n))
}
message("Box-Cox i mianowniki wszystkich okien rolling-origin: PASS")

# Kosztowniejsza kontrola: świeże dopasowania, bez zapisywania lub usuwania RDS.
if ("--modele" %in% args) {
  for (plik in c("03_boxcox", "04_prognozy_bazowe", "05_uzgadnianie")) {
    sys.source(file.path("obliczenia", paste0(plik, ".R")), dane)
  }
  for (n in c("bc_decyzje", "bc_prognozy_finalne", "prognozy_bazowe", "bledy_bazowe",
              "srednie_bazowe", "uzg2_prognozy", "uzg2_podsumowanie", "porownania_05",
              "srednie_05", "poziomy_05")) {
    porownaj(stan[[n]], dane[[n]], paste("Nowe dopasowanie", n))
  }
  message("Świeże dopasowanie modeli i cały końcowy test: PASS")
  kod <- readLines("obliczenia/07_rolling_origin.R", encoding = "UTF-8")
  poczatek_funkcji <- grep("^rolling_wybierz_skale <-", kod)[1L]
  eval(parse(text = kod[seq_len(poczatek_funkcji - 1L)]), dane)
  projekt_wczytaj_funkcje("obliczenia/07_rolling_origin.R", dane)
  okno <- dane$rolling_jeden_poczatek(min(dane$rolling_punkty))
  porownaj(stan$rolling_wyniki_okien[[1L]], okno, "Pierwsze okno rolling-origin")
  message("Świeże pierwsze okno rolling-origin (modele, MIX i uzgodnienia): PASS")
}
