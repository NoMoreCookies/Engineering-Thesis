# Testy uruchamiane na wygenerowanych RDS; nie zastępują pełnego Knit.
source("R/01_cache.R")
stopifnot(length(projekt_etapy) == 6L, "05_uzgadnianie" %in% projekt_etapy)
for (etap in projekt_etapy) {
  f <- projekt_sciezka(etap)
  if (!file.exists(f)) stop("Brak pliku RDS: ",f)
  x <- readRDS(f)
  stopifnot(identical(x$etap,etap),is.list(x$obiekty),length(x$obiekty)>0)
}
params <- dget("R/parametry.R")
source("R/00_wspolne.R")
projekt_wczytaj_etap("07_rolling_origin", envir=.GlobalEnv)
stopifnot(
  length(unique(wezly$id_wezla))==10L,
  length(unique(as.character(daty_walidacji)))==h_walidacji,
  all(is.finite(prognozy_bazowe$prognoza)),
  all(is.finite(uzg2_bc$prognoza)),
  all(uzg2_kontrola$spojne[uzg2_kontrola$metoda != "BASE"])
)
# Metryki i prognozy zewnętrznego testu nie mogą zmienić rozmiarów po migracji.
if (!exists("rolling_podsumowanie")) stop("Brak rolling_podsumowanie")
stopifnot(
  all(c(3L,6L,12L) %in% unique(rolling_podsumowanie$horyzont)),
  all(is.finite(rolling_podsumowanie$MASE)),
  all(is.finite(rolling_podsumowanie$RMSSE)),
  identical(rolling_modele, c("Naive", "SNaive", "ETS", "ARIMA")),
  setequal(rolling_prognozy$rodzina,
           c(rolling_modele, if (rolling_ustawienia$oblicz_mix) "MIX")),
  nrow(rolling_wybory_skali) == length(rolling_punkty) * nrow(wezly) * 2L,
  !anyDuplicated(rolling_wybory_skali[c("n_trening", "id_wezla", "model")]),
  all(rolling_wybory_skali$bc ==
        (rolling_wybory_skali$MASE_TRUE < rolling_wybory_skali$MASE_FALSE))
)
if (rolling_ustawienia$oblicz_mix) {
  stopifnot(all(rolling_wybrane_modele$model %in% rolling_modele),
            nrow(rolling_wybrane_modele) == length(rolling_punkty) * nrow(wezly))
}
message("Kontrole struktury i podstawowych wyników: PASS")
