# 04_prognozy_bazowe: kod obliczeniowy wyciągnięty z pełnego raportu.
# Zasada: NIE rysuje i NIE generuje tabel w PDF. Wyniki zapisuje zewnętrzny runner.
# Źródło prawdy: referencja/raport_oryginalny.Rmd.

# ===== ORYGINALNY CHUNK: modele-i-prognozy (linia 4157) =====
# MODELE I PROGNOZY | dopasowujemy Naive, SNaive, ETS i ARIMA
# oddzielnie do każdego węzła w danych treningowych.
# `forecast` liczy prognozy na daty walidacyjne; walidacja sprawdza
# kompletność i skończoność otrzymanych prognoz punktowych.
# Modele i prognozy powstają tu, a będą narysowane później.

modele_bazowe <- trening |>
  model(
    Naive = NAIVE(mld_usd),
    SNaive = SNAIVE(mld_usd ~ lag(okres_sezonowy)),
    ETS = ETS(mld_usd),
    ARIMA = ARIMA(mld_usd, approximation = FALSE),
    .safely = FALSE
  )

# Prognoza otrzymuje klucze i daty walidacji. Kwoty są używane na wykresie.
prognozy_bazowe <- forecast(modele_bazowe, new_data = select(walidacja, -mld_usd))
stopifnot(
  "Prognozy muszą pokrywać wszystkie miesiące i węzły dla każdego modelu." =
    nrow(prognozy_bazowe) == nrow(walidacja) * length(mable_vars(modele_bazowe)) &&
    all(is.finite(prognozy_bazowe$.mean))
)


# ===== ORYGINALNY CHUNK: prognozy-wykres-dane (linia 4186) =====
# DANE WYKRESU PROGNOZ | ograniczamy historię do ostatnich
# `wyglad$historia_prognoz` miesięcy treningowych i walidacji,
# dołączamy etykiety węzłów do obserwacji i prognoz.

od_kiedy <- max(daty_trening) - (wyglad$historia_prognoz - 1L)
obserwacje <- dane_ts |> filter(data >= od_kiedy) |> z_panelami()
prognozy <- z_panelami(prognozy_bazowe)


# ===== ORYGINALNY CHUNK: komentarz-prognoz-dane (linia 4234) =====
# PORÓWNANIE SZCZYTÓW | identyfikujemy największe wartości obserwacji
# w walidacji i miesiące najwyższej prognozy w każdym modelu.

obserwowane_szczyty <- z_panelami(walidacja) |>
  filter(id_wezla %in% wezly_omawiane$id_wezla) |>
  group_by(id_wezla) |>
  filter(mld_usd == max(mld_usd)) |>
  select(id_wezla, data, wezel, mld_usd) |>
  ungroup()

szczyty_prognoz <- prognozy |>
  filter(id_wezla %in% wezly_omawiane$id_wezla) |>
  group_by(id_wezla, .model) |>
  filter(.mean == max(.mean), n_distinct(.mean) > 1L) |>
  ungroup()


# OCENA PROGNOZ BAZOWYCH | wszystkie modele na tej samej walidacji.
# Mianowniki miar skalowanych pochodzą wyłącznie z treningu,
# z sezonowych różnic w skali oryginalnej (jak w module Boxa-Coxa).
mianowniki_bazowe <- z_panelami(trening) |>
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
    all(is.finite(mianowniki_bazowe$mianownik_mase)) &&
    all(is.finite(mianowniki_bazowe$mianownik_rmsse)) &&
    all(mianowniki_bazowe$mianownik_mase > 0) &&
    all(mianowniki_bazowe$mianownik_rmsse > 0)
)

ocena_prognoz_bazowych <- prognozy |>
  transmute(id_wezla, wezel, data, model = as.character(.model), prognoza = .mean) |>
  left_join(
    z_panelami(walidacja) |>
      select(id_wezla, data, rzeczywiste = mld_usd),
    by = c("id_wezla", "data")
  ) |>
  left_join(mianowniki_bazowe, by = "id_wezla") |>
  mutate(blad = rzeczywiste - prognoza)

stopifnot(
  "Ocena wymaga jednej prognozy każdego modelu na miesiąc i węzeł walidacji." =
    nrow(ocena_prognoz_bazowych) == nrow(walidacja) * 4L &&
    all(is.finite(ocena_prognoz_bazowych$blad)) &&
    nrow(ocena_prognoz_bazowych |>
      count(id_wezla, data, model) |>
      filter(n != 1L)) == 0L
)

bledy_bazowe <- ocena_prognoz_bazowych |>
  group_by(id_wezla, wezel, model) |>
  summarise(
    MAE = mean(abs(blad)),
    RMSE = sqrt(mean(blad^2)),
    MASE = mean(abs(blad)) / first(mianownik_mase),
    RMSSE = sqrt(mean(blad^2) / first(mianownik_rmsse)),
    .groups = "drop"
  ) |>
  arrange(id_wezla, match(model, c("Naive", "SNaive", "ETS", "ARIMA")))

stopifnot(
  "Oczekiwano czterech zestawów skończonych miar dla każdego węzła." =
    nrow(bledy_bazowe) == nrow(wezly) * 4L &&
    all(is.finite(as.matrix(select(bledy_bazowe, MAE, RMSE, MASE, RMSSE))))
)

bledy_bazowe_tabela <- bledy_bazowe |>
  transmute(Szereg = wezel, Model = model, MAE, RMSE, MASE, RMSSE)
