# Import CSV, stała hierarchia 1 -> 2 -> 7 i wspólny podział chronologiczny.
# Kwoty agregujemy przed przeliczeniem na mld USD. Moduł 03 zachowuje własną
# kolejność działań do estymacji, wrażliwej na drobne różnice zaokrągleń.
mapa_grup <- tibble::tribble(
  ~kategoria, ~grupa,
  "Podatki od osób fizycznych", "Grupa 1",
  "Akcyza", "Grupa 1",
  "Podatki od spadków i darowizn", "Grupa 1",
  "Ubezpieczenia i emerytury", "Grupa 2",
  "Podatki od przedsiębiorstw", "Grupa 2",
  "Cła", "Grupa 2",
  "Pozostałe dochody", "Grupa 2"
)

# Plik projektu ma daty YYYY-MM-DD. Brak miesiąca/kodu lub duplikat jest błędem danych.
dane <- readr::read_csv(params$plik_danych,
  col_types = readr::cols(usd = readr::col_double(), .default = readr::col_character()),
  locale = readr::locale(encoding = "UTF-8"), show_col_types = FALSE)
readr::stop_for_problems(dane)
stopifnot(nrow(dane) > 0L, all(c("data", "kod", "usd", "kategoria") %in% names(dane)))
daty <- as.Date(dane$data, format = "%Y-%m-%d")
stopifnot(!anyNA(daty))
dane <- dane |>
  mutate(kod = trimws(kod), kategoria = trimws(kategoria), data = tsibble::yearmonth(daty))
stopifnot(!anyNA(dane$kod), !anyNA(dane$kategoria),
          all(nzchar(dane$kod)), all(nzchar(dane$kategoria)),
          !anyDuplicated(select(dane, data, kod)))
kody_kategorie <- distinct(dane, kod, kategoria)
stopifnot(!anyDuplicated(kody_kategorie$kod))

pozycje <- dane |>
  filter(kategoria != params$etykieta_sumy) |>
  mutate(kategoria = stringr::str_squish(kategoria))
sumy_opublikowane <- filter(dane, kategoria == params$etykieta_sumy)
stopifnot(setequal(pozycje$kategoria, mapa_grup$kategoria))
pozycje <- left_join(pozycje, mapa_grup, by = "kategoria", relationship = "many-to-one")

# Oczekujemy każdego kodu w każdym miesiącu; ujemne kwoty są dozwolone.
miesiace <- seq(min(dane$data), max(dane$data), by = 1)
siatka_kodow <- tidyr::expand_grid(data = miesiace, kod = unique(pozycje$kod))
brakujace_wiersze <- anti_join(siatka_kodow, pozycje, by = c("data", "kod"))
stopifnot(nrow(brakujace_wiersze) == 0L, all(is.finite(pozycje$usd)))

skladniki <- pozycje |>
  group_by(data, grupa, kategoria) |>
  summarise(mld_usd = sum(usd) / 1e9, .groups = "drop")
dane_ts <- skladniki |>
  as_tsibble(index = data, key = c(grupa, kategoria)) |>
  aggregate_key(grupa / kategoria, mld_usd = sum(mld_usd))

# Kolejność identyfikatorów jest wspólna dla danych, prognoz i macierzy sumującej.
wezly <- dane_ts |>
  key_data() |>
  select(-.rows) |>
  mutate(
    poziom = factor(case_when(
      is_aggregated(grupa) ~ "Ogółem",
      is_aggregated(kategoria) ~ "Grupy",
      TRUE ~ "Kategorie"), levels = c("Ogółem", "Grupy", "Kategorie")),
    wezel = case_when(
      poziom == "Ogółem" ~ params$etykieta_sumy,
      poziom == "Grupy" ~ as.character(grupa),
      TRUE ~ as.character(kategoria))) |>
  arrange(poziom, wezel) |>
  mutate(id_wezla = row_number(),
    etykieta_panelu = if_else(poziom == "Kategorie",
      paste0(wezel, " (", as.character(grupa), ")"), wezel),
    panel = factor(etykieta_panelu, levels = unique(etykieta_panelu)))
stopifnot(nrow(wezly) == 10L, sum(wezly$poziom == "Kategorie") == 7L)

# Opublikowany agregat służy wyłącznie do niezależnego porównania z sumą kodów.
kontrola_sumy <- sumy_opublikowane |>
  group_by(data) |>
  summarise(opublikowana = sum(usd), .groups = "drop") |>
  filter(is.finite(opublikowana)) |>
  inner_join(pozycje |>
    group_by(data) |>
    summarise(suma_kodow = sum(usd), .groups = "drop"), by = "data")
n_kategorii <- nrow(mapa_grup)
n_miesiecy <- length(miesiace)
opis_zrodla <- paste0("Źródłem danych jest ", params$zrodlo, ".")

# Te same miesiące odkładamy we wszystkich dziesięciu węzłach.
n_trening <- n_miesiecy - h_walidacji
stopifnot(n_trening >= 3L * okres_sezonowy)
daty_trening <- head(miesiace, n_trening)
daty_walidacji <- tail(miesiace, h_walidacji)
trening <- filter(dane_ts, data %in% daty_trening)
walidacja <- filter(dane_ts, data %in% daty_walidacji)
z_panelami <- function(x) {
  as_tibble(x) |>
    inner_join(wezly, by = c("grupa", "kategoria")) |>
    mutate(miesiac = as.Date(data))
}
pierwszy_miesiac_walidacji <- as.Date(min(daty_walidacji))

motyw_szeregow <- theme_minimal(base_size = wyglad$wykres$tekst) +
  theme(
    text = element_text(colour = wyglad$kolory$tekst),
    axis.text = element_text(colour = wyglad$kolory$tekst),
    panel.grid.major = element_line(colour = wyglad$kolory$siatka, linewidth = 0.25),
    panel.grid.minor = element_blank(),
    strip.background = element_rect(fill = wyglad$kolory$panel, colour = NA),
    strip.text = element_text(face = "bold", colour = wyglad$kolory$tekst),
    panel.spacing = grid::unit(0.85, "lines"),
    legend.position = wyglad$wykres$pozycja_legendy)
