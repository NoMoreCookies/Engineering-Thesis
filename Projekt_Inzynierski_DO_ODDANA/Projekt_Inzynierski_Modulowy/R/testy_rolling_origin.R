# Uruchom z katalogu projektu: Rscript R/testy_rolling_origin.R
# Zgodność z modułem 03 i brak wpływu wartości z przyszłego okna.
source("R/01_cache.R", encoding = "UTF-8")
params <- dget("R/parametry.R")
source("R/00_wspolne.R", encoding = "UTF-8")
projekt_wczytaj_etap("07_rolling_origin", envir = .GlobalEnv)

# Ten sam trening i te same daty muszą odtworzyć wynik sekcji Boxa-Coxa.
okno <- rolling_dopasuj_okno(trening, walidacja)
klucze <- c("id_wezla", "data", "model", "bc")
porownanie <- dplyr::inner_join(
  okno$prognozy, bc_prognozy_finalne,
  by = klucze, suffix = c("_rolling", "_03")
)
stopifnot(nrow(porownanie) == nrow(bc_prognozy_finalne),
          max(abs(porownanie$prognoza_rolling - porownanie$prognoza_03)) < 1e-8)
decyzje <- dplyr::inner_join(okno$wybor_skali, bc_decyzje,
                             by = c("id_wezla", "model"),
                             suffix = c("_rolling", "_03"))
stopifnot(nrow(decyzje) == 2L * nrow(wezly),
          all(decyzje$bc_rolling == decyzje$bc_03))

# Zastąpienie przyszłych obserwacji brakami nie może zmienić dopasowania.
przyszle_bez_obserwacji <- dplyr::mutate(walidacja, mld_usd = NA_real_)
bez_przyszlosci <- rolling_dopasuj_okno(trening, przyszle_bez_obserwacji)
stopifnot(identical(okno, bez_przyszlosci))

# Prognozy i reszty muszą wykorzystywać tę samą skalę w każdym węźle.
skale_prognoz <- dplyr::distinct(okno$prognozy, id_wezla, model, bc)
skale_reszt <- dplyr::distinct(okno$reszty, id_wezla, model, bc)
stopifnot(nrow(skale_prognoz) == nrow(wezly) * 4L,
          nrow(dplyr::anti_join(skale_prognoz, skale_reszt,
                               by = c("id_wezla", "model", "bc"))) == 0L,
          all(okno$parametry$lambda >= 0 & okno$parametry$lambda <= 1))
if (rolling_ustawienia$oblicz_mix) {
  stopifnot(all(rolling_wybrane_modele$model %in% rolling_modele),
            nrow(rolling_wybrane_modele) == length(rolling_punkty) * nrow(wezly))
}
message("Rolling-origin: zgodność z sekcją 03, brak podglądu przyszłości i skale reszt: PASS")
