# 01_dane: kod obliczeniowy wyciągnięty z pełnego raportu.
# Zasada: NIE rysuje i NIE generuje tabel w PDF. Wyniki zapisuje zewnętrzny runner.
# Źródło prawdy: referencja/raport_oryginalny.Rmd.

# ===== ORYGINALNY CHUNK: mapowanie-grup (linia 147) =====
# STAŁA DEFINICJA HIERARCHII | 7 kategorii przypisujemy do dwóch grup.
# Wejście: zdefiniowane tu nazwy; wynik: `mapa_grup` (kategoria, grupa).
# CSV nie musi zawierać kolumny `grupa`; dołączenie nastąpi po imporcie.

# ============================================================
# MAPOWANIE KATEGORII DO GRUP
# ============================================================

# Hierarchia obejmuje 7 kategorii bazowych.
#
# Kategorie przypisano do dwóch grup pośrednich
# według kryterium ilościowego.
#
# Celem podziału jest uzyskanie dwóch agregatów
# o zbliżonych sumach dochodów w przyjętym
# okresie odniesienia.
#
# Przypisanie jest stałe i nie zmienia się
# automatycznie podczas analizy.

mapa_grup <- tibble::tribble(
  ~kategoria,                         ~grupa,

  "Podatki od osób fizycznych",        "Grupa 1",
  "Akcyza",                            "Grupa 1",
  "Podatki od spadków i darowizn",     "Grupa 1",

  "Ubezpieczenia i emerytury",         "Grupa 2",
  "Podatki od przedsiębiorstw",        "Grupa 2",
  "Cła",                               "Grupa 2",
  "Pozostałe dochody",                 "Grupa 2"
)

# Sprawdzenie poprawności definicji grup
stopifnot(
  nrow(mapa_grup) == 7L,
  dplyr::n_distinct(mapa_grup$kategoria) == 7L,
  dplyr::n_distinct(mapa_grup$grupa) == 2L
)


# ===== ORYGINALNY CHUNK: dane-01-wczytanie (linia 189) =====
# IMPORT CSV | wczytujemy daty/kody/kategorie jako tekst i kwoty jako liczby.
# Sprawdzamy istnienie obowiązkowych pól, niepustość oraz problemy parsowania.

# ============================================================
# 1. WCZYTANIE DANYCH
# ============================================================

# Wczytujemy dane źródłowe z pliku CSV.
# Kwoty są liczbami, a pozostałe pola tekstem.

dane <- readr::read_csv(
  params$plik_danych,
  col_types = readr::cols(
    usd = readr::col_double(),
    .default = readr::col_character()
  ),
  locale = readr::locale(encoding = "UTF-8"),
  show_col_types = FALSE
)

# Sprawdzenie wymaganych kolumn
wymagane_kolumny <- c(
  "data", "kod", "usd", "kategoria"
)

stopifnot(
  "Brak wymaganych kolumn w CSV." =
    all(wymagane_kolumny %in% names(dane)),

  "Plik CSV jest pusty." =
    nrow(dane) > 0L
)

# Sprawdzenie problemów wykrytych przez readr
readr::stop_for_problems(dane)


# ===== ORYGINALNY CHUNK: dane-02-daty-i-tekst (linia 227) =====
# NORMALIZACJA | obcinamy spacje i zmieniamy daty YYYY-MM / YYYY-MM-DD
# na indeks miesięczny `yearmonth`, wymagany przez `tsibble`.

# ============================================================
# 2. PRZYGOTOWANIE DAT I TEKSTU
# ============================================================

# Usuwamy zbędne spacje z nazw kategorii
# i identyfikatorów kodów.

dane <- dane |>
  mutate(
    kod = trimws(kod),
    kategoria = trimws(kategoria)
  )

# Dopuszczamy formaty:
# YYYY-MM
# YYYY-MM-DD

tekst_dat <- dane$data

poprawny_format <- !anyNA(tekst_dat) &&
  all(grepl(
    "^\\d{4}-\\d{2}(-\\d{2})?$",
    tekst_dat
  ))

if (!poprawny_format) {
  stop("Niepoprawny format dat w CSV.")
}

# Uzupełniamy pierwszy dzień miesiąca,
# jeżeli podano tylko rok i miesiąc.

daty <- as.Date(
  if_else(
    nchar(tekst_dat) == 7L,
    paste0(tekst_dat, "-01"),
    tekst_dat
  ),
  format = "%Y-%m-%d"
)

if (anyNA(daty)) {
  stop("W CSV wystepuja niepoprawne daty.")
}

# Konwersja na miesięczny indeks tsibble
dane <- dane |>
  mutate(data = tsibble::yearmonth(daty))


# ===== ORYGINALNY CHUNK: dane-03-walidacja (linia 281) =====
# WALIDACJA IDENTYFIKATORÓW | kontrolujemy brakujące opisy, duplikaty
# (data, kod) i jednoznaczność przypisania kodu do kategorii.

# ============================================================
# 3. WALIDACJA DANYCH ŹRÓDŁOWYCH
# ============================================================

# Każda obserwacja musi mieć kod i kategorię.

stopifnot(
  "Brak identyfikatora kodu lub kategorii." =
    !anyNA(dane$kod) &&
    !anyNA(dane$kategoria) &&
    all(nzchar(dane$kod)) &&
    all(nzchar(dane$kategoria))
)

# Każda para (miesiąc, kod) musi być unikalna.

if (anyDuplicated(
  select(dane, data, kod)
) > 0L) {
  stop("Wykryto powtarzajace sie pary miesiac-kod.")
}

# Jeden kod musi należeć do jednej kategorii.

kody_kategorie <- dane |>
  distinct(kod, kategoria)

if (anyDuplicated(kody_kategorie$kod) > 0L) {
  stop("Jeden kod jest przypisany do wielu kategorii.")
}


# ===== ORYGINALNY CHUNK: dane-04-pozycje-i-suma (linia 317) =====
# ROZDZIELENIE DANYCH | `pozycje` przechowują składowe do modelowania,
# `sumy_opublikowane` — wartość agregatu z CSV do niezależnej kontroli.

# ============================================================
# 4. ODDZIELENIE KATEGORII OD SUMY OGÓŁEM
# ============================================================

# Kategorie bazowe są wykorzystywane
# do budowania hierarchii.

pozycje <- dane |>
  filter(kategoria != params$etykieta_sumy)

# Opublikowana suma ogółem służy wyłącznie
# do sprawdzania zgodności danych.

sumy_opublikowane <- dane |>
  filter(kategoria == params$etykieta_sumy)

if (nrow(pozycje) == 0L) {
  stop("Brak kategorii bazowych w CSV.")
}


# ===== ORYGINALNY CHUNK: dane-05-mapowanie (linia 342) =====
# MAPOWANIE | kojarzymy każdą kategorię CSV z grupą przez `mapa_grup`.
# Odchylenia nazw i niejednoznaczności przerywają generowanie raportu.

# ============================================================
# 5. PRZYPISANIE KATEGORII DO GRUP
# ============================================================

# Usuwamy ewentualną kolumnę "grupa" z CSV.
# Grupowanie pochodzi wyłącznie z mapa_grup.

pozycje <- pozycje |>
  select(-any_of("grupa")) |>
  mutate(
    kategoria = stringr::str_squish(kategoria)
  )

# Ujednolicamy nazwy kategorii w mapie grup.
mapa_grup <- mapa_grup |>
  mutate(
    kategoria = stringr::str_squish(kategoria)
  )


# ------------------------------------------------------------
# 5.1. Walidacja zgodności kategorii
# ------------------------------------------------------------

# Kategorie z CSV, których nie ma w mapie
brak_mapowania <- setdiff(
  unique(pozycje$kategoria),
  mapa_grup$kategoria
)

# Kategorie z mapy, których nie ma w CSV
brak_w_danych <- setdiff(
  mapa_grup$kategoria,
  unique(pozycje$kategoria)
)

# Sprawdzenie kompletności przypisania
if (length(brak_mapowania) > 0L) {
  stop(
    "Nie wszystkie kategorie maja przypisana grupe: ",
    paste(brak_mapowania, collapse = ", ")
  )
}

if (length(brak_w_danych) > 0L) {
  stop(
    "Nie wszystkie kategorie z mapy wystepuja w CSV: ",
    paste(brak_w_danych, collapse = ", ")
  )
}

# Sprawdzenie unikalności kategorii w mapie
if (anyDuplicated(mapa_grup$kategoria) > 0L) {
  stop("Mapa grup zawiera powtarzajace sie kategorie.")
}


# ------------------------------------------------------------
# 5.2. Dołączenie grup do danych
# ------------------------------------------------------------

pozycje <- pozycje |>
  left_join(
    mapa_grup,
    by = "kategoria",
    relationship = "many-to-one"
  )


# ------------------------------------------------------------
# 5.3. Kontrola końcowa
# ------------------------------------------------------------

if (anyNA(pozycje$grupa)) {
  stop("Po przypisaniu nadal wystepuja brakujace grupy.")
}


# ===== ORYGINALNY CHUNK: dane-06-kompletnosc (linia 424) =====
# KOMPLETNOŚĆ | porównujemy obserwowane pary (miesiąc, kod)
# z pełną siatką; weryfikujemy też skończoność kwot.

# ============================================================
# 6. KONTROLA KOMPLETNOŚCI OBSERWACJI
# ============================================================

# Tworzymy pełną sekwencję miesięcy.

miesiace <- seq(
  min(dane$data),
  max(dane$data),
  by = 1
)

# Oczekujemy obserwacji każdego kodu
# w każdym miesiącu.

siatka_kodow <- tidyr::expand_grid(
  data = miesiace,
  kod = unique(pozycje$kod)
)

# Szukamy brakujących par miesiąc-kod.

brakujace_wiersze <- anti_join(
  siatka_kodow,
  pozycje,
  by = c("data", "kod")
)

# Kwoty muszą być skończonymi liczbami.

niepoprawne_kwoty <- sum(
  !is.finite(pozycje$usd)
)

if (
  nrow(brakujace_wiersze) > 0L ||
  niepoprawne_kwoty > 0L
) {
  stop(
    sprintf(
      paste(
        "Dane wymagaja uzupelnienia:",
        "%d brakujacych obserwacji,",
        "%d niepoprawnych kwot."
      ),
      nrow(brakujace_wiersze),
      niepoprawne_kwoty
    )
  )
}


# ===== ORYGINALNY CHUNK: dane-07-kategorie (linia 480) =====
# AGREGACJA KATEGORII | sumujemy wpływy według (data, grupa, kategoria)
# i przeliczamy USD na miliardy USD; wynik: `skladniki`.

# ============================================================
# 7. AGREGACJA DO KATEGORII BAZOWYCH
# ============================================================

# Sumujemy wszystkie kody przypisane
# do danej kategorii w danym miesiącu.
#
# Jednostka: miliardy USD.

skladniki <- pozycje |>
  group_by(data, grupa, kategoria) |>
  summarise(
    mld_usd = sum(usd) / 1e9,
    .groups = "drop"
  )


# ===== ORYGINALNY CHUNK: dane-08-agregacja-hierarchii (linia 501) =====
# AGREGACJA HIERARCHICZNA | z `skladniki` budujemy `dane_ts`:
# ogółem → grupy → kategorie. `aggregate_key` zapewnia spójne sumowanie.

# ============================================================
# 8. KONSTRUKCJA HIERARCHICZNYCH SZEREGÓW
# ============================================================

# Tworzymy hierarchię:
#
# Poziom 0: Ogółem
# Poziom 1: Grupa 1, Grupa 2
# Poziom 2: Siedem kategorii
#
# aggregate_key() automatycznie
# wyznacza odpowiednie agregaty.

dane_ts <- skladniki |>
  as_tsibble(
    index = data,
    key = c(grupa, kategoria)
  ) |>
  aggregate_key(
    grupa / kategoria,
    mld_usd = sum(mld_usd)
  )


# ===== ORYGINALNY CHUNK: dane-09-wezly (linia 529) =====
# INDEKS WĘZŁÓW | `wezly` opisuje poziom i identyfikatory wszystkich
# węzłów do późniejszego łączenia wykresów oraz modeli.

# ============================================================
# 9. IDENTYFIKACJA WĘZŁÓW HIERARCHII
# ============================================================

# Pobieramy wszystkie węzły
# wygenerowanej hierarchii.

wezly <- dane_ts |>
  key_data() |>
  select(-.rows) |>
  mutate(

    poziom = factor(
      case_when(
        is_aggregated(grupa) ~ "Ogółem",
        is_aggregated(kategoria) ~ "Grupy",
        TRUE ~ "Kategorie"
      ),
      levels = c(
        "Ogółem",
        "Grupy",
        "Kategorie"
      )
    ),

    wezel = case_when(
      poziom == "Ogółem" ~ params$etykieta_sumy,
      poziom == "Grupy" ~ as.character(grupa),
      TRUE ~ as.character(kategoria)
    )
  ) |>
  arrange(poziom, wezel) |>
  mutate(
    id_wezla = row_number()
  )


# ===== ORYGINALNY CHUNK: dane-10-zgodnosc-sumy (linia 570) =====
# KONTROLA SUMY | `kontrola_sumy` łączy miesięczne sumy po kodach
# z opublikowanym agregatem. Sama różnica będzie pokazana w osobnym chunku.

# ============================================================
# 10. PORÓWNANIE Z OPUBLIKOWANĄ SUMĄ
# ============================================================

# Porównujemy dochody ogółem opublikowane
# przez U.S. Treasury z sumą kodów bazowych.

kontrola_sumy <- sumy_opublikowane |>
  group_by(data) |>
  summarise(
    opublikowana = sum(usd),
    .groups = "drop"
  ) |>
  filter(is.finite(opublikowana)) |>
  inner_join(
    pozycje |>
      group_by(data) |>
      summarise(
        suma_kodow = sum(usd),
        .groups = "drop"
      ),
    by = "data"
  )


# ===== ORYGINALNY CHUNK: dane-11-charakterystyka (linia 599) =====
# METADANE | liczby grup, miesięcy, kategorii i węzłów oraz opis źródła
# są wykorzystywane przez opisy i tabele, bez wyświetlania tutaj.

# ============================================================
# 11. PODSTAWOWE INFORMACJE O ZBIORZE
# ============================================================

n_grup <- n_distinct(mapa_grup$grupa)

n_kategorii <- nrow(mapa_grup)

n_miesiecy <- length(miesiace)

n_szeregow <- nrow(wezly)

opis_zrodla <- if (nzchar(params$zrodlo)) {
  paste0(
    "Źródłem danych jest ",
    params$zrodlo,
    "."
  )
} else {
  ""
}


# ===== ORYGINALNY CHUNK: charakterystyka-dane (linia 2464) =====
# OBLICZENIE WSKAŹNIKÓW | przygotowujemy dwukolumnową ramkę
# `tabela_charakterystyka` bez tworzenia obiektu LaTeX.

tabela_charakterystyka <- tibble(
    Wskaźnik = c(
      "Miesiące",
      "Wiersze w pliku źródłowym",
      "Kody składowe",
      "Kategorie bazowe",
      "Obserwacje miesiąc × kategoria",
      "Brakujące obserwacje składowe",
      "Szeregi w hierarchii"
    ),
    Wartość = c(
      n_miesiecy,
      nrow(dane),
      n_distinct(pozycje$kod),
      n_kategorii,
      nrow(skladniki),
      nrow(brakujace_wiersze),
      nrow(wezly)
    )
  )


# ===== ORYGINALNY CHUNK: sklad-grup-dane (linia 2509) =====
# PRZYGOTOWANIE TABELI | sortujemy grupy i kategorie,
# nadając polskie nagłówki; bez renderowania.

tabela_przypisanie_grup <- mapa_grup |>
  arrange(grupa, kategoria) |>
  select(Grupa = grupa, Kategoria = kategoria)


# ===== ORYGINALNY CHUNK: podzial-dane (linia 2522) =====

# PODZIAŁ CHRONOLOGICZNY | odkładamy ostatnie `h_walidacji` miesięcy
# na walidację, a resztę na trening — jednakowo dla wszystkich węzłów.
# Tworzymy `trening`, `walidacja`, daty oraz ramkę okresów do tabeli.

n_trening <- n_miesiecy - h_walidacji
stopifnot(
  "Po wydzieleniu walidacji trening musi obejmować co najmniej trzy cykle sezonowe." =
    n_trening >= 3L * okres_sezonowy
)

daty_trening <- head(miesiace, n_trening)
daty_walidacji <- tail(miesiace, h_walidacji)

trening <- filter(dane_ts, data %in% daty_trening)
walidacja <- filter(dane_ts, data %in% daty_walidacji)

zakres <- function(x) paste(miesiac(min(x)), miesiac(max(x)), sep = " – ")
tabela_podzial <- tibble(

  )

tabela_podział <- tibble(
    Część = c("Trening", "Walidacja"),
    Okres = c(zakres(daty_trening), zakres(daty_walidacji)),
    Miesiące = c(n_trening, h_walidacji)
  )


# ===== ORYGINALNY CHUNK: ustawienia-paneli-dane (linia 2572) =====
# IDENTYFIKACJA PANELI | wzbogacamy węzły o etykiety oraz grupujemy je
# w zestawy o liczbie paneli określonej w `wyglad`.
# `z_panelami()` dodaje do szeregów nazwy węzłów i indeks typu Date.

wezly <- wezly |>
  mutate(
    etykieta_panelu = if_else(poziom == "Kategorie",
                             paste0(wezel, " (", as.character(grupa), ")"), wezel),
    panel = factor(etykieta_panelu, levels = unique(etykieta_panelu))
  )

na_rysunek <- wyglad$wykres$kolumny * wyglad$wykres$wiersze
zestawy_paneli <- split(wezly$id_wezla, ceiling(wezly$id_wezla / na_rysunek))
wezly_omawiane <- wezly |>
  filter(poziom == "Ogółem" |
           (poziom == "Kategorie" & wezel %in% wyglad$kategorie_do_omowienia))


z_panelami <- function(x) {
  as_tibble(x) |>
    inner_join(wezly, by = c("grupa", "kategoria")) |>
    mutate(miesiac = as.Date(data))
}
pierwszy_miesiac_walidacji <- as.Date(min(daty_walidacji))


# ===== ORYGINALNY CHUNK: ustawienia-paneli-styl (linia 2599) =====
# DEFINICJE STYLU | funkcje `panele_szeregow()` i `motyw_szeregow`
# dostarczają spójnego formatu wszystkich wykresów.
# `tlo_walidacji` i `granica_walidacji` oznaczają obszar testowy.
# To przygotowanie warstw ggplot, nie renderowanie rysunku.

panele_szeregow <- function(skale = "fixed") {
  facet_wrap(vars(panel), scales = skale, ncol = wyglad$wykres$kolumny,
             labeller = labeller(panel = label_wrap_gen(width = wyglad$wykres$zawijanie_etykiet)))
}
motyw_szeregow <- theme_minimal(base_size = wyglad$wykres$tekst) +
  theme(
    text = element_text(colour = wyglad$kolory$tekst),
    axis.text = element_text(colour = wyglad$kolory$tekst),
    panel.grid.major = element_line(colour = wyglad$kolory$siatka, linewidth = 0.25),
    panel.grid.minor = element_blank(),
    strip.background = element_rect(fill = wyglad$kolory$panel, colour = NA),
    strip.text = element_text(face = "bold", colour = wyglad$kolory$tekst),
    panel.spacing = grid::unit(0.85, "lines"),
    legend.position = wyglad$wykres$pozycja_legendy
  )


tlo_walidacji <- annotate(
  "rect", xmin = pierwszy_miesiac_walidacji, xmax = as.Date(Inf, origin = "1970-01-01"),
  ymin = -Inf, ymax = Inf, fill = wyglad$kolory$walidacja
)
granica_walidacji <- geom_vline(
  xintercept = pierwszy_miesiac_walidacji,
  colour = wyglad$kolory$granica, linetype = "dashed", linewidth = 0.35
)
