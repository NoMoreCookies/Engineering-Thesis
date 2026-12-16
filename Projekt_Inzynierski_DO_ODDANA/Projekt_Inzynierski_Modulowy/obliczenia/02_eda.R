# Dane do struktury dochodów, schematu hierarchii i par wykresów EDA.
# Udziały kategorii oraz profile sezonowe korzystają z pełnych lat treningowych.
pelne_lata <- tibble::tibble(data = daty_trening,
  rok = as.integer(format(daty_trening, "%Y"))) |>
  group_by(rok) |>
  filter(n() == okres_sezonowy) |>
  ungroup()
stopifnot(nrow(pelne_lata) > 0L)
udzialy <- skladniki |>
  semi_join(pelne_lata, by = "data") |>
  group_by(grupa, kategoria) |>
  summarise(lacznie = sum(mld_usd), .groups = "drop") |>
  arrange(desc(lacznie))
suma_wplywow <- sum(udzialy$lacznie)
stopifnot(is.finite(suma_wplywow), suma_wplywow > 0)
udzialy <- mutate(udzialy, udzial = lacznie / suma_wplywow)

# Współrzędne dotyczą tylko schematu. Nie zmieniamy kolejności węzłów modeli.
stopifnot(nrow(mapa_grup) == 7L, sum(mapa_grup$grupa == "Grupa 1") == 3L,
          sum(mapa_grup$grupa == "Grupa 2") == 4L)
wezly_schemat <- mapa_grup |>
  mutate(y = c(8, 7, 6, 4, 3, 2, 1), etykieta = stringr::str_wrap(kategoria, width = 26))

# Udziały grup na schemacie odnoszą się do całego treningu, również lat niepełnych.
koniec_treningu <- max(daty_trening)
udzialy_grup <- skladniki |>
  filter(data <= koniec_treningu) |>
  group_by(grupa) |>
  summarise(suma_dochodow = sum(mld_usd), .groups = "drop")
suma_grup <- sum(udzialy_grup$suma_dochodow)
stopifnot(is.finite(suma_grup), suma_grup != 0)
udzialy_grup <- udzialy_grup |>
  mutate(udzial = 100 * suma_dochodow / suma_grup,
    etykieta_grupy = paste0(grupa, "\n",
      formatC(udzial, format = "f", digits = 1, decimal.mark = ","), "%"))
grupy_schemat <- wezly_schemat |>
  group_by(grupa) |>
  summarise(y_min = min(y), y_max = max(y), y = (y_min + y_max) / 2, .groups = "drop") |>
  left_join(udzialy_grup, by = "grupa")
srodek <- mean(grupy_schemat$y)

historia <- z_panelami(dane_ts)
sezony <- trening |>
  z_panelami() |>
  inner_join(pelne_lata, by = "data") |>
  mutate(nr_miesiaca = as.integer(format(miesiac, "%m")))
