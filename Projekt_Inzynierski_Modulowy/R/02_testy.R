# Testy uruchamiane na wygenerowanych RDS; nie zastępują pełnego Knit.
source("R/01_cache.R")
stopifnot(length(projekt_etapy)==7L)
for (etap in projekt_etapy) {
  f <- projekt_sciezka(etap)
  if (!file.exists(f)) stop("Brak pliku RDS: ",f)
  x <- readRDS(f)
  stopifnot(identical(x$etap,etap),is.list(x$obiekty),length(x$obiekty)>0)
}
source("R/00_wspolne.R")
projekt_wczytaj_etap("07_rolling_origin", envir=.GlobalEnv)
stopifnot(
  length(unique(wezly$id_wezla))==10L,
  length(unique(as.character(daty_walidacji)))==h_walidacji,
  all(is.finite(prognozy_bazowe$.mean)),
  all(is.finite(prognozy_boxcox_mld$prognoza))
)
# Metryki i prognozy zewnętrznego testu nie mogą zmienić rozmiarów po migracji.
if (!exists("rolling_podsumowanie")) stop("Brak rolling_podsumowanie")
stopifnot(
  all(c(3L,6L,12L) %in% unique(rolling_podsumowanie$horyzont)),
  all(is.finite(rolling_podsumowanie$RMSE))
)
message("Kontrole struktury i podstawowych wyników: PASS")
