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
