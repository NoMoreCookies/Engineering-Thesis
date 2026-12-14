# 05_prognozy_boxcox: kod obliczeniowy wyciągnięty z pełnego raportu.
# Zasada: NIE rysuje i NIE generuje tabel w PDF. Wyniki zapisuje zewnętrzny runner.
# Źródło prawdy: referencja/raport_oryginalny.Rmd.

# ===== ORYGINALNY CHUNK: boxcox-prognozy-modele (linia 4337) =====
# DANE DLA MODELI | korzystamy z już oszacowanych parametrów Boxa-Coxa.
# `dane_boxcox` zawiera szeregi treningowe po przesunięciu i transformacji;
# niczego nie estymujemy na walidacji i nie modyfikujemy `trening`.

stopifnot(
  "Parametry Boxa-Coxa muszą być skończone dla każdego węzła." =
    nrow(parametry_boxcox) == nrow(wezly) &&
    all(is.finite(parametry_boxcox$lambda)) &&
    all(is.finite(parametry_boxcox$przesuniecie)),
  "Dane treningowe po Boxie-Coxie muszą być kompletne." =
    nrow(dane_boxcox) == nrow(trening) &&
    all(is.finite(dane_boxcox$wartosc_boxcox))
)

trening_boxcox <- dane_boxcox |>
  select(data, grupa, kategoria, wartosc_boxcox) |>
  tsibble::as_tsibble(index = data, key = c(grupa, kategoria))

# Dopasowanie jak w modelach bazowych; do każdego węzła osobno.
modele_boxcox <- trening_boxcox |>
  model(
    ETS_BC = ETS(wartosc_boxcox),
    ARIMA_BC = ARIMA(wartosc_boxcox, approximation = FALSE),
    .safely = FALSE
  )

# Są to jeszcze prognozy NA SKALI TRANSFORMOWANEJ.
prognozy_boxcox_skala <- forecast(
  modele_boxcox,
  new_data = select(walidacja, -mld_usd)
)

stopifnot(
  "Modele Boxa-Coxa muszą prognozować wszystkie węzły i miesiące." =
    nrow(prognozy_boxcox_skala) == nrow(walidacja) * 2L &&
    all(is.finite(prognozy_boxcox_skala$.mean))
)


# ===== ORYGINALNY CHUNK: boxcox-prognozy-odwrocenie (linia 4377) =====
# ODWROTNOŚĆ | prognoza średnia w mld USD, wraz z przybliżoną korektą
# obciążenia. Wariancję bierzemy z rozkładu prognozy modelu ETS/ARIMA.
# Samo `inv_box_cox` wyznacza medianę; nie używamy jej jako średniej.

srednia_odwrocona_boxcox <- function(mu, sigma2, lambda) {
  stopifnot(
    length(lambda) == 1L, is.finite(lambda),
    length(mu) == length(sigma2),
    all(is.finite(mu)), all(is.finite(sigma2)),
    all(sigma2 >= 0)
  )
  if (abs(lambda) < 1e-8) {
    return(exp(mu) * (1 + sigma2 / 2))
  }
  podstawa <- 1 + lambda * mu
  if (any(!is.finite(podstawa)) || any(podstawa <= 0)) {
    stop(paste(
      "Nie można bezpiecznie zastosować korekty średniej Boxa-Coxa:",
      "1 + lambda * prognoza musi być dodatnie."
    ))
  }
  podstawa^(1 / lambda) *
    (1 + (1 - lambda) * sigma2 / (2 * podstawa^2))
}

if (!requireNamespace("distributional", quietly = TRUE)) {
  stop("Brakuje pakietu 'distributional': install.packages('distributional').")
}

prognozy_boxcox_odwrocone <- z_panelami(prognozy_boxcox_skala) |>
  left_join(
    select(parametry_boxcox, id_wezla, lambda, przesuniecie),
    by = "id_wezla"
  ) |>
  group_by(id_wezla, .model) |>
  mutate(
    wariancja_bc = distributional::variance(wartosc_boxcox),
    prognoza_mediana = fabletools::inv_box_cox(.mean, first(lambda)) -
      first(przesuniecie),
    prognoza_srednia = srednia_odwrocona_boxcox(
      .mean, wariancja_bc, first(lambda)
    ) - first(przesuniecie)
  ) |>
  ungroup()

stopifnot(
  "Brak parametru lambda lub przesunięcia dla prognozy." =
    all(is.finite(prognozy_boxcox_odwrocone$lambda)) &&
    all(is.finite(prognozy_boxcox_odwrocone$przesuniecie)),
  "Prognozy po odwróceniu muszą być skończone." =
    all(is.finite(prognozy_boxcox_odwrocone$prognoza_srednia)) &&
    all(is.finite(prognozy_boxcox_odwrocone$prognoza_mediana)),
  "Wariancje prognostyczne muszą być nieujemne." =
    all(is.finite(prognozy_boxcox_odwrocone$wariancja_bc)) &&
    all(prognozy_boxcox_odwrocone$wariancja_bc >= 0)
)

# Nazwy modeli i klucze walidacji zachowujemy do dalszego porównania.
prognozy_boxcox_mld <- prognozy_boxcox_odwrocone |>
  transmute(
    id_wezla, wezel, panel, data, miesiac,
    model = as.character(.model),
    prognoza = prognoza_srednia,
    mediana = prognoza_mediana,
    lambda, przesuniecie
  )

# Kontrola pokrycia dokładnie tych samych dat i węzłów co walidacja.
klucze_walidacji_bc <- z_panelami(walidacja) |>
  select(id_wezla, data)
stopifnot(
  "Każdy model BC musi pokrywać dokładnie zbiór walidacyjny." =
    nrow(prognozy_boxcox_mld) == 2L * nrow(klucze_walidacji_bc) &&
    nrow(anti_join(
      distinct(prognozy_boxcox_mld, id_wezla, data),
      klucze_walidacji_bc, by = c("id_wezla", "data")
    )) == 0L &&
    nrow(anti_join(
      klucze_walidacji_bc,
      distinct(prognozy_boxcox_mld, id_wezla, data),
      by = c("id_wezla", "data")
    )) == 0L
)


# ===== ORYGINALNY CHUNK: boxcox-prognozy-porownanie-dane (linia 4471) =====
# Łączymy tylko ETS i ARIMA z poprzedniej sekcji z ich wersjami BC.
# Kolumna `prognoza` w obu przypadkach ma jednostkę mld USD.

prognozy_bez_bc <- z_panelami(prognozy_bazowe) |>
  filter(.model %in% c("ETS", "ARIMA")) |>
  transmute(
    id_wezla, wezel, panel, data, miesiac,
    model = as.character(.model), prognoza = .mean
  )

porownanie_prognoz_boxcox <- bind_rows(
  prognozy_bez_bc,
  select(prognozy_boxcox_mld,
         id_wezla, wezel, panel, data, miesiac, model, prognoza)
) |>
  left_join(
    z_panelami(walidacja) |>
      select(id_wezla, data, rzeczywiste = mld_usd),
    by = c("id_wezla", "data")
  ) |>
  mutate(
    model = factor(model, levels = c("ETS", "ETS_BC", "ARIMA", "ARIMA_BC")),
    rodzina = if_else(grepl("^ETS", as.character(model)), "ETS", "ARIMA"),
    wariant = if_else(grepl("_BC$", as.character(model)),
                      "Box-Cox", "Bez transformacji")
  )

stopifnot(
  "Oczekiwano czterech wariantów prognozy dla każdego miesiąca i węzła." =
    nrow(porownanie_prognoz_boxcox) == 4L * nrow(walidacja) &&
    all(is.finite(porownanie_prognoz_boxcox$prognoza)) &&
    all(is.finite(porownanie_prognoz_boxcox$rzeczywiste)) &&
    all(!is.na(porownanie_prognoz_boxcox$model)) &&
    nrow(porownanie_prognoz_boxcox |>
      count(id_wezla, data, model) |>
      filter(n != 1L)) == 0L
)

kolory_boxcox_prognozy <- c(
  ETS = wyglad$kolory$modele[["ETS"]],
  ETS_BC = "#19A3A0",
  ARIMA = wyglad$kolory$modele[["ARIMA"]],
  ARIMA_BC = "#BD73B8"
)
linie_boxcox_prognozy <- c(
  ETS = "solid", ETS_BC = "longdash",
  ARIMA = "dotdash", ARIMA_BC = "dashed"
)
etykiety_boxcox_prognozy <- c(
  ETS = "ETS", ETS_BC = "ETS + Box-Cox",
  ARIMA = "ARIMA", ARIMA_BC = "ARIMA + Box-Cox"
)


# ===== ORYGINALNY CHUNK: boxcox-prognozy-bledy-dane (linia 4588) =====
# SKALOWANIE | mianowniki MASE / RMSSE ze zbioru treningowego
# i z sezonowych różnic w oryginalnej skali (nigdy z danych po Boxie-Coxie).

mianowniki_boxcox <- z_panelami(trening) |>
  arrange(id_wezla, data) |>
  group_by(id_wezla) |>
  mutate(roznica_sezonowa = mld_usd - lag(mld_usd, n = okres_sezonowy)) |>
  summarise(
    mianownik_mase = mean(abs(roznica_sezonowa), na.rm = TRUE),
    mianownik_rmsse = mean(roznica_sezonowa^2, na.rm = TRUE),
    .groups = "drop"
  )

stopifnot(
  "Mianowniki MASE / RMSSE muszą być dodatnie i skończone." =
    all(is.finite(mianowniki_boxcox$mianownik_mase)) &&
    all(is.finite(mianowniki_boxcox$mianownik_rmsse)) &&
    all(mianowniki_boxcox$mianownik_mase > 0) &&
    all(mianowniki_boxcox$mianownik_rmsse > 0)
)

bledy_boxcox <- porownanie_prognoz_boxcox |>
  left_join(mianowniki_boxcox, by = "id_wezla") |>
  mutate(blad = rzeczywiste - prognoza) |>
  group_by(id_wezla, wezel, model, rodzina, wariant) |>
  summarise(
    MAE = mean(abs(blad)),
    RMSE = sqrt(mean(blad^2)),
    MASE = mean(abs(blad)) / first(mianownik_mase),
    RMSSE = sqrt(mean(blad^2) / first(mianownik_rmsse)),
    .groups = "drop"
  ) |>
  arrange(id_wezla, rodzina, wariant)

stopifnot(
  "Oczekiwano czterech zestawów miar dla każdego węzła." =
    nrow(bledy_boxcox) == nrow(wezly) * 4L &&
    all(is.finite(as.matrix(select(
      bledy_boxcox, MAE, RMSE, MASE, RMSSE
    ))))
)

tabela_bledow_boxcox <- function(rodzina_modelu) {
  bledy_boxcox |>
    filter(rodzina == rodzina_modelu) |>
    mutate(
      Wariant = if_else(wariant == "Box-Cox", "Z Boxem-Coxem", "Bez transformacji")
    ) |>
    transmute(
      Szereg = wezel, Wariant,
      MAE, RMSE, MASE, RMSSE
    )
}


# ===== ORYGINALNY CHUNK: boxcox-prognozy-podsumowanie-dane (linia 4673) =====
# RÓŻNICE RMSE | nie porównujemy wielkości błędu między różnymi szeregami.
# Porównujemy wyłącznie dwa warianty tej samej rodziny modeli i tego węzła.

porownanie_rmse_boxcox <- bledy_boxcox |>
  select(id_wezla, wezel, rodzina, wariant, RMSE) |>
  tidyr::pivot_wider(names_from = wariant, values_from = RMSE) |>
  mutate(
    roznica_rmse = `Box-Cox` - `Bez transformacji`,
    zmiana_procent = 100 * roznica_rmse / `Bez transformacji`,
    korzystniejszy = case_when(
      abs(roznica_rmse) < 1e-8 ~ "Podobne",
      roznica_rmse < 0 ~ "Z Boxem-Coxem",
      TRUE ~ "Bez transformacji"
    )
  ) |>
  arrange(id_wezla, rodzina)

podsumowanie_boxcox_tabela <- porownanie_rmse_boxcox |>
  transmute(
    Szereg = wezel,
    Model = rodzina,
    `RMSE bez` = `Bez transformacji`,
    `RMSE z BC` = `Box-Cox`,
    `Różnica RMSE` = roznica_rmse,
    `Zmiana (%)` = zmiana_procent,
    Korzystniejszy = korzystniejszy
  )

