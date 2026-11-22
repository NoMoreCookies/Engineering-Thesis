# 02_eda: kod obliczeniowy wyciągnięty z pełnego raportu.
# Zasada: NIE rysuje i NIE generuje tabel w PDF. Wyniki zapisuje zewnętrzny runner.
# Źródło prawdy: referencja/raport_oryginalny.Rmd.

# ===== ORYGINALNY CHUNK: udzialy-kategorii-dane (linia 2638) =====
# UDZIAŁY KATEGORII | wybieramy pełne lata treningu, sumujemy
# dochody w kategoriach i obliczamy ich udział w sumie.
# Tworzymy ramkę tabeli i identyfikujemy kategorię największą.

pelne_lata <- tibble::tibble(
  data = daty_trening,
  rok = as.integer(format(daty_trening, "%Y"))
) |>
  dplyr::group_by(rok) |>
  dplyr::filter(dplyr::n() == okres_sezonowy) |>
  dplyr::ungroup()

if (nrow(pelne_lata) > 0L) {
  udzialy <- skladniki |>
    semi_join(pelne_lata, by = "data") |>
    group_by(grupa, kategoria) |>
    summarise(lacznie = sum(mld_usd), .groups = "drop") |>
    arrange(desc(lacznie))
  suma_wplywow <- sum(udzialy$lacznie)
  if (suma_wplywow != 0) {
    udzialy <- mutate(udzialy, udzial = lacznie / suma_wplywow)
    tabela_udzialy_kategorii <- transmute(udzialy, Kategoria = kategoria, Grupa = grupa,
                `Wpływy (mld USD)` = liczba(lacznie),
                `Udział (%)` = liczba(100 * udzial))
    podpis_udzialy_kategorii <- sprintf("Struktura wpływów w pełnych latach treningowych (%d-%d)",
              min(pelne_lata$rok), max(pelne_lata$rok))
    pierwsza <- slice_head(udzialy, n = 1L)
  }
}


# ===== ORYGINALNY CHUNK: hierarchia-dane (linia 2721) =====
# DANE DO SCHEMATU | na podstawie gotowego `mapa_grup` ustalamy
# pozycje węzłów, udziały grup w treningu i kolory etykiet.
# Nie nadpisujemy `wezly` używanego do prognozowania.

# ============================================================
# 1. PRZYGOTOWANIE WĘZŁÓW DO WIZUALIZACJI
# ============================================================

# Korzystamy z istniejącej mapa_grup.
# Nie definiujemy kategorii ponownie.
#
# Obiekt wezly z modelowania pozostaje bez zmian.
#
# Współrzędne y określają jedynie położenie
# kategorii na schemacie.

stopifnot(
  nrow(mapa_grup) == 7L,
  sum(mapa_grup$grupa == "Grupa 1") == 3L,
  sum(mapa_grup$grupa == "Grupa 2") == 4L
)

wezly_schemat <- mapa_grup |>
  mutate(
    y = c(8, 7, 6, 4, 3, 2, 1),
    etykieta = stringr::str_wrap(kategoria, width = 26)
  )

# ============================================================
# 2. OBLICZENIE UDZIAŁÓW GRUP
# ============================================================

# Używamy tego samego horyzontu walidacji,
# który wykorzystujemy w modelowaniu.

daty <- sort(unique(skladniki$data))

if (length(daty) <= h_walidacji) {
  stop("Za mało obserwacji do wyznaczenia treningu.")
}

koniec_treningu <- daty[
  length(daty) - h_walidacji
]

# Obiekt skladniki zawiera już kolumnę grupa.
# Nie wykonujemy ponownego inner_join().

udzialy_grup <- skladniki |>
  filter(data <= koniec_treningu) |>
  group_by(grupa) |>
  summarise(
    suma_dochodow = sum(mld_usd),
    .groups = "drop"
  )

suma_grup <- sum(udzialy_grup$suma_dochodow)

if (!is.finite(suma_grup) || suma_grup == 0) {
  stop("Nie można obliczyć udziałów grup.")
}

udzialy_grup <- udzialy_grup |>
  mutate(
    udzial = 100 * suma_dochodow / suma_grup,
    etykieta_grupy = paste0(
      grupa, "\n",
      formatC(
        udzial,
        format = "f",
        digits = 1,
        decimal.mark = ","
      ),
      "%"
    )
  )

# ============================================================
# 3. POZYCJE GRUP NA SCHEMACIE
# ============================================================

grupy_schemat <- wezly_schemat |>
  group_by(grupa) |>
  summarise(
    y_min = min(y),
    y_max = max(y),
    y = (y_min + y_max) / 2,
    .groups = "drop"
  ) |>
  left_join(
    udzialy_grup,
    by = "grupa"
  )

# Pozycja głównego agregatu
srodek <- mean(grupy_schemat$y)

# ============================================================
# 4. KOLORY KATEGORII
# ============================================================

# Wykorzystujemy istniejącą paletę projektu.
# Każda kategoria otrzymuje jeden stały kolor.

paleta_hierarchii <- setNames(
  paleta[1:7],
  wezly_schemat$kategoria
)


# ===== ORYGINALNY CHUNK: zgodnosc-sumy-dane (linia 2967) =====
# PRZELICZENIE | wyznaczamy maksymalną bezwzględną różnicę
# między sumą kodów a opublikowaną sumą miesięczną.

if (nrow(kontrola_sumy) > 0L) {
  roznica <- max(abs(kontrola_sumy$opublikowana - kontrola_sumy$suma_kodow))
}


# ===== ORYGINALNY CHUNK: historia-dane (linia 2998) =====
# DANE HISTORYCZNE | dołączamy do `dane_ts` nazwy węzłów
# i konwertujemy indeks miesięczny na daty dla osi wykresów.

historia <- z_panelami(dane_ts)


# ===== ORYGINALNY CHUNK: sezonowosc-dane (linia 3125) =====
# DANE SEZONOWE | wybieramy pełne lata treningowe,
# identyfikujemy miesiąc kalendarzowy i definiujemy etykiety miesięcy.

sezony <- trening |>
  z_panelami() |>
  inner_join(pelne_lata, by = "data") |>
  mutate(nr_miesiaca = as.integer(format(miesiac, "%m")))

nazwy_miesiecy <- c("sty", "lut", "mar", "kwi", "maj", "cze",
                   "lip", "sie", "wrz", "paź", "lis", "gru")


# ===== ORYGINALNY CHUNK: wnioski-sezonowe-dane (linia 3220) =====
# WNIOSKI SEZONOWE | wyznaczamy dla każdego węzła miesiąc
# powtarzającego się maksimum, jeżeli jest jednoznaczny.

szczyty_roku <- sezony |>
  group_by(panel, id_wezla, rok) |>
  filter(mld_usd == max(mld_usd)) |>
  filter(n() == 1L) |>
  ungroup() |>
  count(panel, id_wezla, nr_miesiaca) |>
  group_by(panel, id_wezla) |>
  filter(n == max(n), n > 1L) |>
  filter(n() == 1L) |>
  ungroup() |>
  inner_join(select(wezly_omawiane, id_wezla, wezel), by = "id_wezla")
pelne_nazwy_miesiecy <- c("styczniu", "lutym", "marcu", "kwietniu", "maju", "czerwcu",
                          "lipcu", "sierpniu", "wrześniu", "październiku", "listopadzie", "grudniu")


# ===== ORYGINALNY CHUNK: dane-acf (linia 3262) =====
# OBLICZANIE ACF | dla każdej serii wyznaczamy korelacje
# dla opóźnień od 1 do ustalonego maksimum, zaznaczamy wielokrotności
# 12 miesięcy i orientacyjną granicę 95%; wynik `acf_trening`.

oblicz_acf <- function(y) {
  lag_max <- min(wyglad$cykle_acf * okres_sezonowy, length(y) - 1L)
  acf_y <- if (all(y == y[1L])) {
    rep(NA_real_, lag_max)
  } else {
    as.numeric(stats::acf(y, lag.max = lag_max, plot = FALSE)$acf)[-1L]
  }
  tibble(
    opoznienie = seq_len(lag_max),
    acf = acf_y,
    roczne = opoznienie %% okres_sezonowy == 0L,
    granica = qnorm(0.975) / sqrt(length(y))
  )
}

acf_trening <- z_panelami(trening) |>
  arrange(data) |>
  group_by(id_wezla) |>
  group_modify(~ oblicz_acf(.x$mld_usd)) |>
  ungroup() |>
  left_join(wezly, by = "id_wezla")


# ===== ORYGINALNY CHUNK: wnioski-acf-dane (linia 3400) =====
# WNIOSKI Z ACF | zliczamy powtarzające się roczne maksima
# i wyznaczamy szereg z największą średnią krótką autokorelacją.

wzorce_acf <- acf_trening |>
  group_by(id_wezla, wezel) |>
  arrange(opoznienie, .by_group = TRUE) |>
  summarise(
    szczyty_roczne = sum(
      roczne & acf > granica & acf > lag(acf, default = -Inf) & acf > lead(acf, default = -Inf),
      na.rm = TRUE
    ),
    srednia_acf_krotka = mean(acf[opoznienie <= 3L]),
    .groups = "drop"
  )
sezonowe <- filter(wzorce_acf, szczyty_roczne >= 2L)
najwieksza_acf <- wzorce_acf |>
  filter(is.finite(srednia_acf_krotka)) |>
  slice_max(srednia_acf_krotka, n = 1L, with_ties = FALSE)


# ===== ORYGINALNY CHUNK: acf-roznic-dane (linia 3450) =====
# DANE PORÓWNAWCZE | liczymy ACF pierwszych różnic
# i łączymy je z ACF poziomów dla wybranych węzłów.

acf_roznice <- z_panelami(trening) |>
  filter(id_wezla %in% wezly_omawiane$id_wezla) |>
  arrange(data) |>
  group_by(id_wezla) |>
  group_modify(~ oblicz_acf(diff(.x$mld_usd))) |>
  ungroup() |>
  left_join(wezly, by = "id_wezla") |>
  mutate(seria = "Pierwsza różnica")

acf_porownanie <- bind_rows(
  acf_trening |> filter(id_wezla %in% wezly_omawiane$id_wezla) |> mutate(seria = "Poziom"),
  acf_roznice
) |>
  arrange(id_wezla, match(seria, c("Poziom", "Pierwsza różnica"))) |>
  mutate(panel_porownania = paste(wezel, seria, sep = " | "),
         panel_porownania = factor(panel_porownania, levels = unique(panel_porownania)))


# ===== ORYGINALNY CHUNK: komentarz-roznic-dane (linia 3481) =====
# WNIOSKI Z RÓŻNICOWANIA | wyciągamy ACF przy opóźnieniu 1
# dla poziomów i pierwszych różnic i łączymy te wartości w jednym wierszu.

acf_najkrotsza <- acf_porownanie |>
  filter(opoznienie == 1L, is.finite(acf)) |>
  select(id_wezla, wezel, seria, acf) |>
  tidyr::pivot_wider(names_from = seria, values_from = acf)
