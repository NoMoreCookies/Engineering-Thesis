# Moduł 03. Wewnętrzny wybór skali i ponowne dopasowanie przed testem.
# Zbiory wejściowe modeli zawierają wyłącznie obserwacje dostępne w chwili prognozy.
minimum_boxcox <- 0.5
if (!requireNamespace("forecast", quietly = TRUE)) {
  stop("Do estymacji modeli i transformacji Boxa-Coxa potrzebny jest pakiet forecast.")
}

# W prezentacji najpierw skalowano każdą pozycję do mld USD i dopiero
# potem sumowano kategorie w ustalonej kolejności. Odtwarzamy tę samą
# arytmetykę, bo dobór modeli może reagować na różnice zaokrągleń.
bc_dane_treningowe <- function(proba) {
  daty <- sort(unique(proba$data))
  kwoty <- pozycje |>
    filter(data %in% daty) |>
    transmute(data, kod, kwota = usd / 1e9) |>
    tidyr::pivot_wider(names_from = kod, values_from = kwota) |>
    arrange(data)
  stopifnot(identical(kwoty$data, daty))
  dol <- cbind(kwoty[["20"]], kwoty[["80"]], kwoty[["90"]],
               rowSums(kwoty[c("50", "60", "70")]), kwoty[["30"]],
               kwoty[["100"]], kwoty[["110"]])
  # Nazwy i przypisania do grup pochodzą z modułu 01.
  mapa <- distinct(pozycje, kod, kategoria, grupa)
  kat <- mapa[match(c("20", "80", "90", "50", "30", "100", "110"), mapa$kod), ]
  S <- rbind(rep(1, ncol(dol)), kat$grupa == "Grupa 1", kat$grupa == "Grupa 2",
             diag(ncol(dol)))
  rownames(S) <- c(params$etykieta_sumy, "Grupa 1", "Grupa 2", kat$kategoria)
  Y <- dol %*% t(S)
  nazwy <- z_panelami(proba)$wezel
  kwota <- Y[cbind(match(proba$data, daty), match(nazwy, colnames(Y)))]
  stopifnot(all(is.finite(kwota)), max(abs(kwota - proba$mld_usd)) < 1e-8)
  proba$mld_usd <- kwota
  proba
}
bc_trening <- bc_dane_treningowe(trening)

bc_ts <- function(y, daty) {
  poczatek <- as.Date(min(daty))
  ts(y, frequency = okres_sezonowy,
     start = c(as.integer(format(poczatek, "%Y")), as.integer(format(poczatek, "%m"))))
}

bc_przygotuj <- function(proba) {
  parametry_boxcox <- z_panelami(proba) |>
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
  przesuniete_boxcox <- z_panelami(proba) |>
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
          bc_ts(wartosc_przesunieta, data),
          method = "guerrero",
          lower = 0,
          upper = 1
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

  dane_boxcox <- przesuniete_boxcox |>
    left_join(
      select(parametry_boxcox, id_wezla, lambda),
      by = "id_wezla"
    ) |>
    group_by(id_wezla) |>
    mutate(
      wartosc_boxcox = if (is.finite(first(lambda))) {
        as.numeric(forecast::BoxCox(wartosc_przesunieta, first(lambda)))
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
        forecast::InvBoxCox(wartosc_boxcox, first(lambda)) -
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
  stopifnot(all(between(parametry_boxcox$lambda, 0, 1)),
            all(is.finite(dane_boxcox$wartosc_boxcox)))
  list(parametry = parametry_boxcox, dane = dane_boxcox,
       przesuniete = przesuniete_boxcox, lambda = lambda_boxcox)
}

# W obu próbach i na obu skalach stosujemy ustawienia z prezentacji.
# Każdy model jest dobierany od nowa, również po dołączeniu roku oceny.
bc_prognozuj <- function(proba, przygotowane, h, zapisz_reszty = FALSE) {
  przyszlosc <- max(proba$data) + seq_len(h)
  wezly_proby <- split(przygotowane$dane, przygotowane$dane$id_wezla)
  wyniki <- lapply(wezly_proby, function(d) {
    d <- arrange(d, data)
    stopifnot(identical(d$data, sort(unique(proba$data))))
    y <- bc_ts(d$mld_usd, d$data)
    lambda <- first(d$lambda)
    przes <- first(d$przesuniecie)
    z <- forecast::BoxCox(y + przes, lambda)

    jedna_prognoza <- function(nazwa, po_bc) {
      x <- if (po_bc) z else y
      fc <- switch(nazwa,
        Naive = forecast::naive(x, h = h),
        SNaive = forecast::snaive(x, h = h),
        ETS = forecast::forecast(
          forecast::ets(x, additive.only = TRUE), h = h, level = 95),
        ARIMA = forecast::forecast(
          forecast::auto.arima(x, seasonal = TRUE, stepwise = TRUE,
                               approximation = FALSE), h = h, level = 95)
      )
      pred <- as.numeric(fc$mean)
      stopifnot(length(pred) == h, all(is.finite(pred)),
                all(abs(as.numeric(time(fc$mean)) -
                    (as.numeric(tail(time(y), 1)) + seq_len(h) / okres_sezonowy)) < 1e-8))
      kwota <- pred
      v <- bez_korekty <- rep(NA_real_, h)
      if (po_bc) {
        # Tak jak w prezentacji odtwarzamy wariancję osobno dla każdego
        # kroku z 95-procentowego przedziału na skali przekształconej.
        v <- ((as.numeric(fc$upper[, 1]) - as.numeric(fc$lower[, 1])) /
                (2 * qnorm(0.975)))^2
        stopifnot(all(is.finite(v)), all(1 + lambda * pred > 0))
        bez_korekty <- forecast::InvBoxCox(pred, lambda) - przes
        kwota <- forecast::InvBoxCox(pred, lambda, biasadj = TRUE, fvar = v) - przes
      }
      prognozy <- tibble(id_wezla = first(d$id_wezla), wezel = first(d$wezel), data = przyszlosc,
             model = nazwa, bc = po_bc, struktura = fc$method, prognoza = as.numeric(kwota),
             mu_bc = if (po_bc) pred else NA_real_, wariancja_bc = v,
             bez_korekty = as.numeric(bez_korekty))
      reszty <- NULL
      if (zapisz_reszty) {
        dopasowane <- as.numeric(stats::fitted(fc))
        stopifnot(length(dopasowane) == nrow(d))
        if (po_bc) {
          stopifnot(all(1 + lambda * dopasowane[is.finite(dopasowane)] > 0))
          dopasowane <- forecast::InvBoxCox(dopasowane, lambda, biasadj = TRUE, fvar = v[1]) - przes
        }
        reszty <- tibble(id_wezla = first(d$id_wezla), data = d$data,
                         model = nazwa, bc = po_bc, blad = d$mld_usd - dopasowane)
      }
      list(prognozy = prognozy, reszty = reszty)
    }
    zwykle <- lapply(c("Naive", "SNaive", "ETS", "ARIMA"), jedna_prognoza, po_bc = FALSE)
    po_transformacji <- lapply(c("ETS", "ARIMA"), jedna_prognoza, po_bc = TRUE)
    warianty <- c(zwykle, po_transformacji)
    list(prognozy = bind_rows(lapply(warianty, function(w) w$prognozy)),
         reszty = bind_rows(lapply(warianty, function(w) w$reszty)))
  })
  kandydaci <- bind_rows(lapply(wyniki, function(w) w$prognozy)) |>
    arrange(id_wezla, model, bc, data)
  stopifnot(nrow(kandydaci) == 6L * h * nrow(wezly),
            !anyDuplicated(kandydaci[c("id_wezla", "model", "bc", "data")]),
            all(is.finite(kandydaci$prognoza)),
            all(is.finite(kandydaci$bez_korekty[kandydaci$bc])),
            all(kandydaci$data > max(proba$data)))
  list(prognozy = kandydaci, reszty = bind_rows(lapply(wyniki, function(w) w$reszty)))
}

# Jedno odcięcie sezonu wewnątrz treningu. Żadna wartość testowa nie wchodzi do oceny.
bc_h <- okres_sezonowy
bc_daty_oceny <- tail(daty_trening, bc_h)
bc_uczenie <- bc_trening |> filter(data < min(bc_daty_oceny))
bc_obserwacje <- bc_trening |>
  filter(data %in% bc_daty_oceny) |>
  z_panelami() |>
  select(id_wezla, data, rzeczywiste = mld_usd)
stopifnot(max(bc_uczenie$data) + 1L == min(bc_daty_oceny),
          max(bc_daty_oceny) < min(daty_walidacji),
          nrow(bc_obserwacje) == bc_h * nrow(wezly))

bc_skale <- z_panelami(bc_uczenie) |>
  arrange(id_wezla, data) |>
  group_by(id_wezla) |>
  summarise(skala = mean(abs(diff(mld_usd, lag = okres_sezonowy))), .groups = "drop")
stopifnot(all(is.finite(bc_skale$skala) & bc_skale$skala > 0))

bc_parametry_uczenia <- bc_przygotuj(bc_uczenie)
bc_walidacja <- bc_prognozuj(bc_uczenie, bc_parametry_uczenia, bc_h)$prognozy |>
  left_join(bc_obserwacje, by = c("id_wezla", "data")) |>
  left_join(bc_skale, by = "id_wezla") |>
  mutate(blad = rzeczywiste - prognoza, bezwzgledny = abs(blad))
stopifnot(all(is.finite(bc_walidacja$blad)))

bc_miary <- bc_walidacja |>
  group_by(id_wezla, wezel, model, bc) |>
  summarise(miesiace = n(), MAE = mean(bezwzgledny),
            MASE = MAE / first(skala), .groups = "drop")
bc_bazowe <- bc_miary |> filter(!bc)
bc_oceny <- bc_miary |> filter(model %in% c("ETS", "ARIMA"))
stopifnot(nrow(bc_bazowe) == 4L * nrow(wezly),
          nrow(bc_oceny) == 4L * nrow(wezly),
          all(is.finite(bc_miary$MASE)), all(bc_miary$miesiace == bc_h))

# Pary obejmują identyczne daty i wspólny mianownik. Dodatnia różnica oznacza zysk.
bc_miesiace <- bc_walidacja |>
  filter(model %in% c("ETS", "ARIMA")) |>
  mutate(wariant = if_else(bc, "po", "bez")) |>
  select(id_wezla, wezel, model, data, rzeczywiste, skala, wariant, prognoza, bezwzgledny) |>
  tidyr::pivot_wider(names_from = wariant, values_from = c(prognoza, bezwzgledny)) |>
  mutate(zysk = bezwzgledny_bez - bezwzgledny_po, zysk_mase = zysk / skala)

bc_decyzje <- bc_oceny |>
  mutate(wariant = if_else(bc, "po", "bez")) |>
  select(id_wezla, wezel, model, wariant, MAE, MASE) |>
  tidyr::pivot_wider(names_from = wariant, values_from = c(MAE, MASE)) |>
  mutate(spadek = MASE_bez - MASE_po,
         poprawa_proc = 100 * spadek / na_if(MASE_bez, 0),
         bc = MASE_po < MASE_bez) |>
  left_join(
    bc_miesiace |>
      group_by(id_wezla, model) |>
      summarise(wygrane = sum(zysk > 0),
                miesiac_wplywowy = data[which.max(abs(zysk))],
                zysk_wplywowy = zysk[which.max(abs(zysk))],
                # Co stałoby się z decyzją po pominięciu każdej z 12 ocen?
                za_bc_po_pominieciu = sum(sum(zysk) - zysk > 0),
                sredni_zysk = mean(zysk_mase), .groups = "drop"),
    by = c("id_wezla", "model")
  ) |>
  mutate(stabilny = if_else(bc, za_bc_po_pominieciu == bc_h, za_bc_po_pominieciu == 0),
         wybor = if_else(bc, "Box-Cox", "Bez BC")) |>
  arrange(id_wezla, model)
stopifnot(nrow(bc_decyzje) == 2L * nrow(wezly),
          !anyDuplicated(bc_decyzje[c("id_wezla","model")]),
          all(abs(bc_decyzje$spadek - bc_decyzje$sredni_zysk) < 1e-9))

# Po zamknięciu decyzji ponownie szacujemy parametry na całym treningu.
bc_pelny <- bc_przygotuj(bc_trening)
parametry_boxcox <- bc_pelny$parametry
przesuniete_boxcox <- bc_pelny$przesuniete
lambda_boxcox <- bc_pelny$lambda
dane_boxcox <- bc_pelny$dane

bc_dopasowanie <- bc_prognozuj(bc_trening, bc_pelny, h_walidacji, zapisz_reszty = TRUE)
bc_kandydaci <- bc_dopasowanie$prognozy
bc_reszty_kandydatow <- bc_dopasowanie$reszty
stopifnot(nrow(bc_reszty_kandydatow) == 6L * nrow(bc_trening),
          !anyDuplicated(bc_reszty_kandydatow[c("id_wezla", "model", "bc", "data")]),
          max(bc_reszty_kandydatow$data) < min(daty_walidacji))
rm(bc_dopasowanie)
bc_plan <- bind_rows(
  select(bc_decyzje, id_wezla, model, bc),
  bc_bazowe |> filter(model %in% c("Naive", "SNaive")) |> select(id_wezla, model, bc)
)
bc_prognozy_finalne <- bc_kandydaci |>
  semi_join(bc_plan, by = c("id_wezla","model","bc")) |>
  select(id_wezla, wezel, data, model, bc, prognoza) |>
  left_join(select(wezly, id_wezla, grupa, kategoria, poziom), by = "id_wezla") |>
  mutate(wariant = if_else(bc, "Box-Cox", "Bez BC"))
stopifnot(nrow(bc_prognozy_finalne) == 4L * nrow(wezly) * h_walidacji,
          !anyDuplicated(bc_prognozy_finalne[c("id_wezla","model","data")]),
          setequal(bc_prognozy_finalne$data, daty_walidacji),
          nrow(distinct(bc_prognozy_finalne, id_wezla, model, bc)) == nrow(bc_plan))
rm(bc_pelny)

# Diagnostyka korekty średniej w wybranych prognozach po ponownej estymacji.
# Nie używamy informacji o zrealizowanych wpływach z okresu końcowego.
bc_korekta <- bc_kandydaci |>
  filter(bc) |>
  semi_join(bc_plan, by = c("id_wezla", "model", "bc")) |>
  left_join(select(parametry_boxcox, id_wezla, lambda, przesuniecie), by = "id_wezla") |>
  left_join(
    bc_kandydaci |> filter(!bc) |> select(id_wezla, model, data, bez_bc = prognoza),
    by = c("id_wezla", "model", "data")
  ) |>
  mutate(sigma_bc = sqrt(wariancja_bc), korekta = prognoza - bez_korekty)
stopifnot(nrow(bc_korekta) == sum(bc_decyzje$bc) * h_walidacji,
          all(is.finite(bc_korekta$bez_bc)),
          all(is.finite(bc_korekta$korekta)))

# Diagnostyka pełnego treningu. Jej wyniki nie uczestniczą w wyborze skali.
bloki_boxcox <- z_panelami(bc_trening) |>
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

tabela_statusu_boxcox <- parametry_boxcox |>
  transmute(
    Szereg = wezel,
    `Min. przed` = minimum,
    `Niedodatnie` = niedodatnie,
    `Stała c` = przesuniecie,
    `Min. po` = minimum_po,
    `Lambda` = lambda
  )

obserwacje_niedodatnie_boxcox <- z_panelami(bc_trening) |>
  filter(mld_usd <= 0) |>
  arrange(id_wezla, data) |>
  transmute(
    Szereg = wezel,
    `Miesiąc` = format(as.Date(data), "%Y-%m"),
    `Wpływy (mld USD)` = mld_usd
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
