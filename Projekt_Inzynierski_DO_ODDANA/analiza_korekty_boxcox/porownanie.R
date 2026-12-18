# Osobna analiza wrazliwosci. Nie zmienia kodu, raportow ani cache projektu.
# Uruchom z katalogu glownego repozytorium: Rscript analiza_korekty_boxcox/porownanie.R
invisible(Sys.setlocale('LC_CTYPE', 'Polish_Poland.utf8'))
options(width = 180, dplyr.summarise.inform = FALSE)
suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(tibble)
  library(tsibble)
  library(fable)
  library(fabletools)
})
out <- 'analiza_korekty_boxcox'
source_file <- 'Projekt_jednoplikowy/raport_calosc.Rmd'
input_file <- 'Projekt_jednoplikowy/DANE/DANE_FINANSOWE.csv'
protected <- c(source_file, input_file, list.files('Projekt_Inzynierski_Modulowy/cache', full.names = TRUE, recursive = TRUE))
protected <- protected[!dir.exists(protected)]
before <- tools::md5sum(protected)
lines <- readLines(source_file, encoding = 'UTF-8', warn = FALSE)
chunk <- function(label) {
  start <- which(startsWith(lines, paste0('```{r ', label, ',')))
  stopifnot(length(start) == 1L)
  end <- start + which(trimws(lines[(start + 1L):length(lines)]) == '```')[1L]
  parse(text = lines[(start + 1L):(end - 1L)], encoding = 'UTF-8')
}
params <- list(plik_danych = normalizePath(input_file, winslash = '/'),
               zrodlo = 'Monthly Treasury Statement', etykieta_sumy = 'Ogółem')
okres_sezonowy <- h_walidacji <- 12L
cat('Odtwarzanie danych z aktualnego CSV i kodu raportu...\n'); flush.console()
# Wykonujemy oryginalny blok przygotowania danych do definicji z_panelami.
# Pomijamy konfiguracje skladu dokumentu i motywu wykresow.
for (expr in chunk('obliczenia-01-dane')) {
  eval(expr)
  if (is.call(expr) && identical(expr[[1L]], as.name('<-')) &&
      identical(expr[[2L]], as.name('z_panelami'))) break
}
cat('Dopasowanie oryginalnych modeli w dwoch podzialach (bez edycji funkcji)...\n'); flush.console()
started <- Sys.time()
eval(chunk('obliczenia-03-boxcox'))
cat('Modele gotowe po', round(as.numeric(difftime(Sys.time(), started, units = 'secs')), 1), 's.\n'); flush.console()

internal <- bc_walidacja |> filter(model %in% c('ETS', 'ARIMA'))
final_observations <- z_panelami(walidacja) |>
  select(id_wezla, data, rzeczywiste = mld_usd)
final_scales <- z_panelami(bc_trening) |> arrange(id_wezla, data) |>
  group_by(id_wezla) |>
  summarise(skala = mean(abs(diff(mld_usd, lag = okres_sezonowy))))
external <- bc_kandydaci |> filter(model %in% c('ETS', 'ARIMA')) |>
  left_join(final_observations, by = c('id_wezla', 'data')) |>
  left_join(final_scales, by = 'id_wezla')
prepare <- function(x, period) {
  x |> transmute(okres = period, id_wezla, wezel, data, model, bc, rzeczywiste, skala,
                 z_korekta = prognoza, bez_korekty,
                 wariancja_bc)
}
all <- bind_rows(prepare(internal, 'ocena_wewnetrzna'), prepare(external, 'walidacja_koncowa'))
stopifnot(nrow(all) == 960L, !anyNA(all$rzeczywiste), all(is.finite(all$skala)))
details <- all |> filter(bc) |>
  mutate(roznica_mld = z_korekta - bez_korekty,
         roznica_proc = if_else(abs(bez_korekty) > 1e-8, 100 * roznica_mld / abs(bez_korekty), NA_real_),
         blad_z = rzeczywiste - z_korekta, blad_bez = rzeczywiste - bez_korekty)
stopifnot(nrow(details) == 480L, all(is.finite(details$bez_korekty)),
          all(details$roznica_mld >= -1e-8))
series <- details |> group_by(okres, id_wezla, wezel, model) |>
  summarise(n = n(), srednia_roznica_mld = mean(roznica_mld), max_roznica_mld = max(abs(roznica_mld)),
            wplyw_proc = 100 * mean(abs(roznica_mld)) / mean(abs(bez_korekty)),
            MAE_z = mean(abs(blad_z)), MAE_bez = mean(abs(blad_bez)),
            RMSE_z = sqrt(mean(blad_z^2)), RMSE_bez = sqrt(mean(blad_bez^2)),
            MASE_z = MAE_z / first(skala), MASE_bez = MAE_bez / first(skala), .groups = 'drop') |>
  mutate(zmiana_MAE_proc_po_usunieciu = 100 * (MAE_bez / MAE_z - 1),
         zmiana_RMSE_proc_po_usunieciu = 100 * (RMSE_bez / RMSE_z - 1))
summary <- series |> group_by(okres, model) |>
  summarise(szeregi = n(), sredni_wplyw_proc = mean(wplyw_proc), max_wplyw_proc = max(wplyw_proc),
            sredni_MASE_z = mean(MASE_z), sredni_MASE_bez = mean(MASE_bez),
            sredni_RMSE_z = mean(RMSE_z), sredni_RMSE_bez = mean(RMSE_bez),
            lepsze_MAE_bez = sum(MAE_bez < MAE_z), lepsze_RMSE_bez = sum(RMSE_bez < RMSE_z),
            .groups = 'drop') |>
  mutate(zmiana_sredniego_MASE_proc = 100 * (sredni_MASE_bez / sredni_MASE_z - 1))
baseline <- all |> filter(!bc) |> group_by(okres, id_wezla, model) |>
  summarise(MASE_oryginal = mean(abs(rzeczywiste - z_korekta)) / first(skala), .groups = 'drop')
decisions <- series |> left_join(baseline, by = c('okres', 'id_wezla', 'model')) |>
  mutate(BC_z = MASE_z < MASE_oryginal, BC_bez = MASE_bez < MASE_oryginal,
         zmiana_wyboru = BC_z != BC_bez)
# Tylko wewnetrzna ocena sluzy do wyboru skali. Zbior koncowy jest ocena dodatkowa.
choices <- decisions |> filter(okres == 'ocena_wewnetrzna') |>
  select(id_wezla, model, BC_z, BC_bez)
final <- all |> filter(okres == 'walidacja_koncowa') |>
  left_join(choices, by = c('id_wezla', 'model')) |>
  filter((bc & BC_z) | (!bc & !BC_z)) |>
  mutate(prognoza_bez = if_else(bc, bez_korekty, z_korekta)) |>
  group_by(id_wezla, wezel, model, bc) |>
  summarise(MASE_z = mean(abs(rzeczywiste - z_korekta)) / first(skala),
            MASE_bez = mean(abs(rzeczywiste - prognoza_bez)) / first(skala), .groups = 'drop')
final_summary <- final |> group_by(model) |>
  summarise(szeregi_BC = sum(bc), MASE_z = mean(MASE_z), MASE_bez = mean(MASE_bez), .groups = 'drop')
after <- tools::md5sum(protected)
stopifnot(identical(before, after))
write_csv <- function(x, name) readr::write_csv(x, file.path(out, name))
write_csv(details, 'prognozy_szczegolowe.csv')
write_csv(series, 'porownanie_szeregow.csv')
write_csv(summary, 'podsumowanie.csv')
write_csv(decisions, 'wybor_transformacji.csv')
write_csv(final, 'walidacja_przy_stalym_wyborze.csv')
write_csv(final_summary, 'walidacja_przy_stalym_wyborze_podsumowanie.csv')
cat('\nPODSUMOWANIE (mniejsze MASE i RMSE = lepiej)\n'); print(as.data.frame(summary), row.names = FALSE)
cat('\nSZCZEGOLY WEWNETRZNE\n'); print(as.data.frame(filter(series, okres == 'ocena_wewnetrzna')), row.names = FALSE)
cat('\nZMIANY WYBORU WEWNETRZNEGO\n'); print(as.data.frame(filter(decisions, okres == 'ocena_wewnetrzna', zmiana_wyboru)), row.names = FALSE)
cat('\nWALIDACJA KONCOWA PRZY STALYM WYBORZE SKALI\n'); print(as.data.frame(final_summary), row.names = FALSE)
cat('\nNAJWIEKSZY WPLYW\n'); print(as.data.frame(arrange(series, desc(wplyw_proc)) |> head(8)), row.names = FALSE)
cat('\nOKRESY\n'); print(all |> group_by(okres) |> summarise(od = min(data), do = max(data)))
cat('\nOryginalny Rmd, CSV i cache pozostaly niezmienione (MD5).\n')
capture.output(sessionInfo(), file = file.path(out, 'sesja_R.txt'))
write_csv(tibble(plik = names(before), md5_przed = unname(before), md5_po = unname(after)), 'kontrola_plikow.csv')
