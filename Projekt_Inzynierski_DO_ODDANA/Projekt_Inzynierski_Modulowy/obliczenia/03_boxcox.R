# 03_boxcox: kod obliczeniowy wyciągnięty z pełnego raportu.
# Zasada: NIE rysuje i NIE generuje tabel w PDF. Wyniki zapisuje zewnętrzny runner.
# Źródło prawdy: referencja/raport_oryginalny.Rmd.

# ===== ORYGINALNY CHUNK: boxcox-parametry-dane (linia 3558) =====
# PARAMETRY | przesunięcie dobieramy osobno dla każdego szeregu
# tylko na zbiorze treningowym. Nie zmieniamy oryginalnych danych.

if (!requireNamespace("forecast", quietly = TRUE)) {
  stop("Brakuje pakietu 'forecast'. Zainstaluj go: install.packages('forecast').")
}

minimum_boxcox <- 0.5  # mld USD; próg diagnostyczny, do porównań

parametry_boxcox <- z_panelami(trening) |>
  group_by(id_wezla, wezel) |>
  summarise(
    minimum = min(mld_usd),
    niedodatnie = sum(mld_usd <= 0),
    liczba_obserwacji = n(),
    odchylenie_szeregu = sd(mld_usd),
    .groups = "drop"
  ) |>
  mutate(
    przesuniecie = pmax(0, minimum_boxcox - minimum),
    minimum_po = minimum + przesuniecie
  )

# Dane do estymacji parametru: zawsze dodatnie po przesunięciu.
przesuniete_boxcox <- z_panelami(trening) |>
  arrange(id_wezla, data) |>
  left_join(
    select(parametry_boxcox, id_wezla, przesuniecie),
    by = "id_wezla"
  ) |>
  mutate(wartosc_przesunieta = mld_usd + przesuniecie)

stopifnot(
  "Po przesunięciu wszystkie obserwacje muszą być dodatnie." =
    all(is.finite(przesuniete_boxcox$wartosc_przesunieta) &
          przesuniete_boxcox$wartosc_przesunieta > 0),
  "Minimum nie może być poniżej ustalonego progu." =
    all(parametry_boxcox$minimum_po >= minimum_boxcox - 1e-9)
)

lambda_boxcox <- przesuniete_boxcox |>
  group_by(id_wezla) |>
  summarise(
    lambda = if (
      n() >= 2L * okres_sezonowy &&
      is.finite(sd(wartosc_przesunieta)) &&
      sd(wartosc_przesunieta) > 0
    ) {
      unname(forecast::BoxCox.lambda(
        ts(wartosc_przesunieta, frequency = okres_sezonowy),
        method = "guerrero",
        lower = -0.9,
        upper = 2
      ))
    } else {
      NA_real_
    },
    .groups = "drop"
  )

parametry_boxcox <- parametry_boxcox |>
  left_join(lambda_boxcox, by = "id_wezla") |>
  mutate(
    status = case_when(
      liczba_obserwacji < 2L * okres_sezonowy ~ "Za mało obserwacji",
      !is.finite(odchylenie_szeregu) |
        odchylenie_szeregu <= 0 ~ "Brak zmienności",
      !is.finite(lambda) ~ "Nie wyznaczono lambda",
      przesuniecie > 0 ~ "Transformacja z przesunięciem",
      TRUE ~ "Transformacja bez przesunięcia"
    )
  ) |>
  arrange(id_wezla)


# ===== ORYGINALNY CHUNK: boxcox-bloki-dane (linia 3634) =====
# Bloki diagnostyczne: pełne odcinki po 12 miesięcy
# liczone wstecz od końca treningu. Początkowy niepełny blok pomijamy.
# Mogą różnić się od zestawu podokresów użytych wewnątrz feasts::guerrero().
bloki_boxcox <- z_panelami(trening) |>
  arrange(id_wezla, data) |>
  group_by(id_wezla) |>
  mutate(
    pozycja = row_number(),
    pomin_poczatek = n() %% okres_sezonowy
  ) |>
  filter(pozycja > pomin_poczatek) |>
  mutate(blok = (row_number() - 1L) %/% okres_sezonowy + 1L) |>
  ungroup() |>
  select(-pozycja, -pomin_poczatek)

stopifnot(
  "Każdy blok diagnostyczny musi mieć 12 miesięcy." =
    all((bloki_boxcox |>
           count(id_wezla, blok))$n == okres_sezonowy)
)


# ===== ORYGINALNY CHUNK: boxcox-diagnoza-na-dane (linia 3666) =====
tabela_statusu_boxcox <- parametry_boxcox |>
  transmute(
    Szereg = wezel,
    `Min. przed` = minimum,
    `Niedodatnie` = niedodatnie,
    `Stała c` = przesuniecie,
    `Min. po` = minimum_po,
    `Lambda` = lambda
  )

obserwacje_niedodatnie_boxcox <- z_panelami(trening) |>
  filter(mld_usd <= 0) |>
  arrange(id_wezla, data) |>
  transmute(
    Szereg = wezel,
    `Miesiąc` = format(as.Date(data), "%Y-%m"),
    `Wpływy (mld USD)` = mld_usd
  )


# ===== ORYGINALNY CHUNK: boxcox-transformacja-dane (linia 3714) =====
# TRANSFORMACJA DIAGNOSTYCZNA | dla każdego węzła używamy
# przesunięcia i lambda oszacowanych tylko na treningu.
# Prognozy bazowe w dalszej części raportu nie są zmieniane.

dane_boxcox <- przesuniete_boxcox |>
  left_join(
    select(parametry_boxcox, id_wezla, lambda),
    by = "id_wezla"
  ) |>
  group_by(id_wezla) |>
  mutate(
    wartosc_boxcox = if (is.finite(first(lambda))) {
      fabletools::box_cox(wartosc_przesunieta, first(lambda))
    } else {
      rep(NA_real_, n())
    }
  ) |>
  ungroup()

# Kontrola odtworzenia oryginalnej skali (nie prognoza).
dane_boxcox <- dane_boxcox |>
  group_by(id_wezla) |>
  mutate(
    wartosc_odtworzona = if (is.finite(first(lambda))) {
      fabletools::inv_box_cox(wartosc_boxcox, first(lambda)) -
        first(przesuniecie)
    } else {
      rep(NA_real_, n())
    }
  ) |>
  ungroup()

stopifnot(
  "Transformacja odwrotna musi odzyskiwać serię oryginalną." =
    all(abs(dane_boxcox$wartosc_odtworzona - dane_boxcox$mld_usd) < 1e-6,
        na.rm = TRUE),
  "Dla wszystkich oszacowanych lambda odtworzenie musi być skończone." =
    all(is.finite(dane_boxcox$wartosc_odtworzona[
      is.finite(dane_boxcox$lambda)]))
)

# Do statystyk wybieramy pełne bloki po 12 miesięcy.
statystyki_boxcox <- bloki_boxcox |>
  select(id_wezla, data, blok) |>
  inner_join(dane_boxcox, by = c("id_wezla", "data")) |>
  group_by(id_wezla, wezel, panel, blok) |>
  summarise(
    srednia_przed = mean(mld_usd),
    sd_przed = sd(mld_usd),
    srednia_po = if (all(is.finite(wartosc_boxcox))) {
      mean(wartosc_boxcox)
    } else {
      NA_real_
    },
    sd_po = if (all(is.finite(wartosc_boxcox))) {
      sd(wartosc_boxcox)
    } else {
      NA_real_
    },
    .groups = "drop"
  )


# ===== ORYGINALNY CHUNK: boxcox-ocena-dane (linia 3982) =====
# MIARY POMOCNICZE | korelacja poziomu ze zmiennością oraz CV odchyleń
# standardowych w kolejnych blokach. Porównania tylko w obrębie węzła.

korelacja_boxcox <- function(x, y) {
  poprawne <- is.finite(x) & is.finite(y)
  if (sum(poprawne) < 4L ||
      dplyr::n_distinct(x[poprawne]) < 2L ||
      dplyr::n_distinct(y[poprawne]) < 2L) {
    return(NA_real_)
  }
  cor(x[poprawne], y[poprawne], method = "spearman")
}

cv_boxcox <- function(x) {
  if (length(x) < 2L || any(!is.finite(x)) || mean(x) <= 0) {
    return(NA_real_)
  }
  sd(x) / mean(x)
}

ocena_boxcox <- statystyki_boxcox |>
  group_by(id_wezla, wezel) |>
  summarise(
    cv_sd_przed = cv_boxcox(sd_przed),
    cv_sd_po = cv_boxcox(sd_po),
    rho_przed = korelacja_boxcox(srednia_przed, sd_przed),
    rho_po = korelacja_boxcox(srednia_po, sd_po),
    .groups = "drop"
  ) |>
  left_join(parametry_boxcox, by = c("id_wezla", "wezel")) |>
  arrange(id_wezla)

# Jawna kontrola interpretacji: brak λ oznacza brak transformacji,
# a nie przyjęcie λ=0 ani λ=1.
tabela_boxcox <- ocena_boxcox |>
  transmute(
    Szereg = wezel,
    `Min. przed` = minimum,
    `Stała c` = przesuniecie,
    `Min. po` = minimum_po,
    `Lambda` = lambda,
    `CV SD przed` = cv_sd_przed,
    `CV SD po` = cv_sd_po
  )

tabela_korelacji_boxcox <- ocena_boxcox |>
  transmute(
    Szereg = wezel,
    `Spearman przed` = rho_przed,
    `Spearman po` = rho_po
  )
