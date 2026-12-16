# Ocena czterech prognoz z modułu 03. Ten etap nie dopasowuje modeli.
modele_04 <- c("Naive", "SNaive", "ETS", "ARIMA")
prognozy_bazowe <- bc_prognozy_finalne |>
  select(id_wezla, wezel, poziom, data, model, bc, prognoza)

# Średnie MASE do porównań w modułach 04 i 06.
# Każdy przekazany zestaw zawiera po jednym błędzie dla każdego węzła.
srednie_mase_hierarchii <- function(miary) {
  stopifnot(nrow(miary) == nrow(wezly),
            setequal(miary$id_wezla, wezly$id_wezla),
            all(is.finite(miary$MASE)),
            !anyNA(miary$poziom))
  srednie_poziomow <- tapply(miary$MASE, as.character(miary$poziom), mean)
  stopifnot(setequal(names(srednie_poziomow), c("Ogółem", "Grupy", "Kategorie")))
  tibble(MASE_wezly = mean(miary$MASE), MASE_poziomy = mean(srednie_poziomow))
}

mianowniki_bazowe <- z_panelami(bc_trening) |>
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

ocena_prognoz_bazowych <- prognozy_bazowe |>
  left_join(
    z_panelami(walidacja) |>
      select(id_wezla, data, rzeczywiste = mld_usd),
    by = c("id_wezla", "data")
  ) |>
  left_join(mianowniki_bazowe, by = "id_wezla") |>
  mutate(blad = rzeczywiste - prognoza)

stopifnot(
  "Ocena wymaga jednej prognozy każdego modelu na miesiąc i węzeł walidacji." =
    nrow(ocena_prognoz_bazowych) == nrow(walidacja) * length(modele_04) &&
    setequal(ocena_prognoz_bazowych$model, modele_04) &&
    setequal(ocena_prognoz_bazowych$data, daty_walidacji) &&
    all(is.finite(ocena_prognoz_bazowych$blad)) &&
    nrow(ocena_prognoz_bazowych |>
      count(id_wezla, data, model) |>
      filter(n != 1L)) == 0L
)

bledy_bazowe <- ocena_prognoz_bazowych |>
  group_by(id_wezla, wezel, poziom, model) |>
  summarise(
    MAE = mean(abs(blad)),
    RMSE = sqrt(mean(blad^2)),
    MASE = mean(abs(blad)) / first(mianownik_mase),
    RMSSE = sqrt(mean(blad^2) / first(mianownik_rmsse)),
    .groups = "drop"
  ) |>
  arrange(id_wezla, match(model, modele_04))

stopifnot(
  "Oczekiwano czterech zestawów skończonych miar dla każdego węzła." =
    nrow(bledy_bazowe) == nrow(wezly) * 4L &&
    all(is.finite(as.matrix(select(bledy_bazowe, MAE, RMSE, MASE, RMSSE))))
)

srednie_bazowe <- bledy_bazowe |>
  group_by(model) |>
  group_modify(~ srednie_mase_hierarchii(.x)) |>
  ungroup()
