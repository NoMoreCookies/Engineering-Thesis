# Odczyt wynikow poprzedniej analizy i marginesow z oryginalnego cache.
# Nie przelicza uzgadniania ani rolling-origin i nie zapisuje do cache.
invisible(Sys.setlocale('LC_CTYPE', 'Polish_Poland.utf8'))
options(width = 160)
suppressPackageStartupMessages({library(dplyr); library(readr); library(tsibble); library(fabletools)})
d <- read_csv('analiza_korekty_boxcox/wybor_transformacji.csv', show_col_types = FALSE)
choices <- d |> filter(okres == 'ocena_wewnetrzna') |>
  transmute(id_wezla, model, wybrano_z = BC_z, wybrano_bez = BC_bez)
node_scores <- d |> filter(okres == 'walidacja_koncowa') |>
  left_join(choices, by = c('id_wezla', 'model')) |>
  mutate(poziom = case_when(id_wezla == 1 ~ 'Ogolem', id_wezla %in% c(2, 3) ~ 'Grupy', TRUE ~ 'Kategorie'),
         aktualny_MASE = if_else(wybrano_z, MASE_z, MASE_oryginal),
         bez_korekty_staly_wybor_MASE = if_else(wybrano_z, MASE_bez, MASE_oryginal),
         bez_korekty_nowy_wybor_MASE = if_else(wybrano_bez, MASE_bez, MASE_oryginal))
comparison <- node_scores |> group_by(model) |>
  summarise(across(c(aktualny_MASE, bez_korekty_staly_wybor_MASE, bez_korekty_nowy_wybor_MASE), mean)) |>
  mutate(wagi = 'rowne_wezly')
comparison <- bind_rows(comparison, node_scores |> group_by(model, poziom) |>
  summarise(across(c(aktualny_MASE, bez_korekty_staly_wybor_MASE, bez_korekty_nowy_wybor_MASE), mean), .groups = 'drop') |>
  group_by(model) |> summarise(across(c(aktualny_MASE, bez_korekty_staly_wybor_MASE, bez_korekty_nowy_wybor_MASE), mean)) |>
  mutate(wagi = 'rowne_poziomy'))
cat('SWIEZE WYNIKI: KONCOWE MODELE BAZOWE\n'); print(as.data.frame(comparison), row.names = FALSE)
write_csv(comparison, 'analiza_korekty_boxcox/wplyw_na_modele_bazowe.csv')
for (stage in c('04_prognozy_bazowe', '05_uzgadnianie', '07_rolling_origin')) {
  cat('\nCACHE:', stage, '\n')
  x <- suppressWarnings(readRDS(paste0('Projekt_Inzynierski_Modulowy/cache/', stage, '.rds')))$obiekty
  if (stage == '04_prognozy_bazowe') {
    print(as.data.frame(x$srednie_bazowe), digits = 9)
  } else if (stage == '05_uzgadnianie') {
    z <- x$srednie_05
    print(names(z)); print(z |> filter(model %in% c('ETS', 'ARIMA'), metoda == 'BASE'))
    print(z |> filter(model %in% c('ETS', 'ARIMA', 'MIX'), metoda != 'BASE') |>
            group_by(model) |> slice_min(MASE_wezly, n = 3, with_ties = FALSE))
  } else {
    z <- x$rolling_podsumowanie
    print(names(z))
    print(z |> filter(horyzont == 12, metoda == 'BASE'))
    print(z |> filter(horyzont == 12, rodzina %in% c('ETS', 'ARIMA', 'MIX'), metoda != 'BASE') |>
            group_by(rodzina) |> slice_min(MASE, n = 3, with_ties = FALSE))
  }
}
