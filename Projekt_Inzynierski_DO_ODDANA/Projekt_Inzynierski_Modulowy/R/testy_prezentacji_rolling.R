# Uruchom z korzenia projektu: Rscript R/testy_prezentacji_rolling.R
# Odczytuje cache; nie dopasowuje modeli i nie zmienia wyników eksperymentu.
source("R/07_rolling_prezentacja.R")
stopifnot(requireNamespace("tsibble", quietly = TRUE))
o <- readRDS("cache/07_rolling_origin.rds")$obiekty

porownaj <- function(a, b, klucze) {
  a <- dplyr::arrange(a, dplyr::across(dplyr::all_of(klucze)))
  b <- dplyr::arrange(b, dplyr::across(dplyr::all_of(klucze)))
  stopifnot(identical(as.data.frame(a[klucze]), as.data.frame(b[klucze])),
    isTRUE(all.equal(a$MASE, b$MASE, tolerance = 1e-12)),
    isTRUE(all.equal(a$RMSSE, b$RMSSE, tolerance = 1e-12)))
}

# Agregacja dla wykresów musi odtwarzać wynik modułu, w tym RMSSE
# liczone z kwadratów błędów w węźle, a nie ze średnich RMSSE okien.
podsumowanie <- rolling_agreguj_bledy(o$rolling_bledy, o$rolling_ustawienia$horyzonty)
porownaj(podsumowanie, o$rolling_podsumowanie, c("horyzont", "rodzina", "metoda"))
zmiany <- rolling_zmiany(podsumowanie, c("horyzont", "rodzina"))
stopifnot(all(zmiany$zmiana_MASE[zmiany$metoda == "BASE"] == 0),
          all(zmiany$zmiana_RMSSE[zmiany$metoda == "BASE"] == 0))

# Średnia MASE okien równej długości musi odpowiadać średniej łącznej.
okna <- rolling_agreguj_bledy(o$rolling_bledy, o$rolling_ustawienia$horyzonty,
                            c("n_trening", "poczatek"))
okna_mase <- okna |> dplyr::group_by(horyzont, rodzina, metoda) |>
  dplyr::summarise(MASE_okna = mean(MASE), .groups = "drop") |>
  dplyr::inner_join(podsumowanie, by = c("horyzont", "rodzina", "metoda"))
stopifnot(max(abs(okna_mase$MASE - okna_mase$MASE_okna)) < 1e-12,
          nrow(okna) == length(o$rolling_punkty) * nrow(podsumowanie))

# Ponowna agregacja zapisanych prognoz testowych nie może zmieniać H=12.
test_bledy <- o$uzg2_prognozy |>
  dplyr::left_join(o$uzg2_walidacja, by = c("id_wezla", "data")) |>
  dplyr::left_join(o$mianowniki_bazowe, by = "id_wezla") |>
  dplyr::mutate(krok = match(data, sort(unique(data))),
    blad_skalowany = abs(mld_usd - prognoza) / mianownik_mase,
    blad_kwadrat_skalowany = (mld_usd - prognoza)^2 / mianownik_rmsse)
test <- rolling_agreguj_bledy(test_bledy, max(o$rolling_ustawienia$horyzonty))
porownaj(test, o$uzg2_podsumowanie, c("rodzina", "metoda"))

# Chronologia, parametry i kompletność danych wykorzystanych w rozdziale.
stopifnot(identical(o$rolling_punkty, seq.int(o$rolling_ustawienia$minimum_trening,
    length(o$daty_trening) - o$rolling_ustawienia$maksimum_horyzontu,
    o$rolling_ustawienia$krok_poczatku)),
  max(o$rolling_prognozy$data) <= max(o$daty_trening),
  max(o$daty_trening) < min(o$daty_walidacji),
  nrow(o$rolling_wybory_skali) == length(o$rolling_punkty) * 2L * nrow(o$uzg2_meta))

# Pas testu musi podlegać tej samej odwróconej osi iteracji co okna.
source("R/01_cache.R")
projekt_wczytaj_funkcje("R/00_wspolne.R", .GlobalEnv)
wyglad <- ustawienia_wygladu()
motyw_szeregow <- o$motyw_szeregow
schemat <- ggplot2::ggplot_build(rolling_schemat(o$rolling_ustawienia, o$rolling_punkty,
                                              o$daty_trening, o$daty_walidacji))
stopifnot(all(schemat$data[[1L]]$ymin < 0), all(schemat$data[[1L]]$ymax < 0),
          nrow(schemat$data[[2L]]) == 12L,
          min(schemat$data[[1L]]$xmin) > max(schemat$data[[2L]]$xmax))
message("OK: agregacje MASE/RMSSE, zmiany względem BASE, okna, test końcowy, chronologia i schemat.")
