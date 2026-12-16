# 07_rolling_origin: lokalny wybór skali jak w module 03 i uzgadnianie prognoz.
# Zasada: NIE rysuje i NIE generuje tabel w PDF. Wyniki zapisuje zewnętrzny runner.

# ===== ORYGINALNY CHUNK: rolling-konfiguracja (linia 5648) =====
# ============================================================
# KONFIGURACJA ROLLING-ORIGIN — odrębna od h_walidacji
# ============================================================
rolling_ustawienia <- list(
  minimum_trening = 72L,     # Sześć pełnych cykli miesięcznych.
  krok_poczatku = 3L,        # Kolejne początki co trzy miesiące.
  maksimum_horyzontu = 12L,
  horyzonty = c(3L, 6L, 12L),
  oblicz_mix = TRUE         # Zagnieżdżony wybór; kosztowny obliczeniowo.
)
stopifnot(
  rolling_ustawienia$minimum_trening >= 5L * okres_sezonowy,
  rolling_ustawienia$krok_poczatku >= 1L,
  identical(rolling_ustawienia$horyzonty, c(3L, 6L, 12L)),
  rolling_ustawienia$maksimum_horyzontu == max(rolling_ustawienia$horyzonty),
  length(daty_trening) >= rolling_ustawienia$minimum_trening +
    rolling_ustawienia$maksimum_horyzontu
)
rolling_punkty <- seq.int(
  from = rolling_ustawienia$minimum_trening,
  to = length(daty_trening) - rolling_ustawienia$maksimum_horyzontu,
  by = rolling_ustawienia$krok_poczatku
)
stopifnot(length(rolling_punkty) >= 1L)
rolling_modele <- c("Naive", "SNaive", "ETS", "ARIMA")
rolling_rodziny <- c(rolling_modele, if (rolling_ustawienia$oblicz_mix) "MIX")
rolling_daty_poczatkow <- as.Date(daty_trening[rolling_punkty])


# ===== ORYGINALNY CHUNK: rolling-funkcje-modeli (linia 5713) =====
# Wybór skali na ostatnich 12 miesiącach wyłącznie lokalnego treningu.
# Korzystamy z tych samych modeli, lambda [0, 1] i korekty co w module 03.
rolling_wybierz_skale <- function(ucz) {
  daty <- sort(unique(ucz$data))
  stopifnot(length(daty) >= 4L * okres_sezonowy)
  ucz_wew <- dplyr::filter(ucz, data %in% head(daty, -okres_sezonowy))
  test_wew <- dplyr::filter(ucz, data %in% tail(daty, okres_sezonowy))
  przygotowane <- bc_przygotuj(ucz_wew)
  kandydaci <- bc_prognozuj(ucz_wew, przygotowane, okres_sezonowy)$prognozy
  rzeczywiste <- z_panelami(test_wew) |>
    dplyr::transmute(id_wezla, data, rzeczywiste = mld_usd)
  skale <- rolling_mianowniki(ucz_wew)
  oceny <- kandydaci |>
    dplyr::filter(model %in% c("ETS", "ARIMA")) |>
    dplyr::left_join(rzeczywiste, by = c("id_wezla", "data")) |>
    dplyr::left_join(skale, by = "id_wezla") |>
    dplyr::group_by(id_wezla, model, bc) |>
    dplyr::summarise(
      MASE = mean(abs(rzeczywiste - prognoza)) / dplyr::first(mianownik_mase),
      .groups = "drop"
    ) |>
    tidyr::pivot_wider(names_from = bc, values_from = MASE,
                       names_prefix = "MASE_") |>
    dplyr::mutate(bc = MASE_TRUE < MASE_FALSE)
  stopifnot(nrow(oceny) == 2L * nrow(uzg2_meta),
            !anyDuplicated(oceny[c("id_wezla", "model")]),
            all(is.finite(oceny$MASE_TRUE)), all(is.finite(oceny$MASE_FALSE)),
            max(ucz_wew$data) < min(test_wew$data))
  oceny
}

#' Dopasowuje cztery metody po lokalnym wyborze skali dla ETS i ARIMA.
#' @param ucz Hierarchiczny tsibble z obserwacjami treningowymi.
#' @param przyszle Hierarchiczny tsibble z miesiącami do prognozowania.
#' @param z_resztami Czy obliczyć dodatkowo reszty jednokrokowe.
#' @return Lista: prognozy i reszty w mld USD, parametry BC, wybór skali.
#' @details Wybór i ponowna estymacja wykorzystują wyłącznie ucz.
rolling_dopasuj_okno <- function(ucz, przyszle, z_resztami = TRUE) {
  daty_ucz <- sort(unique(ucz$data))
  daty_przyszle <- sort(unique(przyszle$data))
  stopifnot(
    length(daty_ucz) >= 4L * okres_sezonowy,
    length(daty_przyszle) >= 1L,
    identical(daty_przyszle, max(daty_ucz) + seq_along(daty_przyszle)),
    nrow(ucz) == length(daty_ucz) * nrow(uzg2_meta),
    nrow(przyszle) == length(daty_przyszle) * nrow(uzg2_meta)
  )
  ucz <- bc_dane_treningowe(ucz)
  wybor_skali <- rolling_wybierz_skale(ucz)
  plan <- dplyr::bind_rows(
    dplyr::select(wybor_skali, id_wezla, model, bc),
    tidyr::crossing(id_wezla = uzg2_meta$id_wezla,
                    model = c("Naive", "SNaive"), bc = FALSE)
  )
  przygotowane <- bc_przygotuj(ucz)
  dopasowanie <- bc_prognozuj(ucz, przygotowane, length(daty_przyszle),
                             zapisz_reszty = z_resztami)
  prognozy <- dopasowanie$prognozy |>
    dplyr::semi_join(plan, by = c("id_wezla", "model", "bc")) |>
    dplyr::select(id_wezla, data, model, bc, prognoza)
  stopifnot(
    !anyDuplicated(prognozy[c("id_wezla", "data", "model")]),
    nrow(prognozy) == nrow(przyszle) * length(rolling_modele),
    all(is.finite(prognozy$prognoza)),
    setequal(prognozy$model, rolling_modele),
    setequal(prognozy$data, daty_przyszle)
  )
  reszty <- NULL
  if (z_resztami) {
    reszty <- dopasowanie$reszty |>
      dplyr::semi_join(plan, by = c("id_wezla", "model", "bc")) |>
      dplyr::select(id_wezla, data, model, bc, blad)
    stopifnot(nrow(reszty) == nrow(ucz) * length(rolling_modele),
              !anyDuplicated(reszty[c("id_wezla", "data", "model")]),
              max(reszty$data) < min(daty_przyszle))
  }
  list(prognozy = prognozy, reszty = reszty,
       parametry = przygotowane$parametry, wybor_skali = wybor_skali)
}

# ============================================================
# rolling_wybierz_modele() — wewnętrzne 12 miesięcy dla MIX
# ============================================================
#' Wybiera rodzinę o najmniejszym RMSE w każdym węźle.
#' @param ucz Wyłącznie lokalny trening bieżącego punktu startowego.
#' @return Tabela id_wezla i model; nie używa zewnętrznej walidacji.
#' @details Cztery metody; ETS i ARIMA wybierają skalę na wcześniejszym oknie.
#' @examples # rolling_wybierz_modele(fragment_treningu)
rolling_wybierz_modele <- function(ucz) {
  # --- 1. Chronologiczny podział lokalnego treningu ----------
  daty <- sort(unique(ucz$data))
  stopifnot(length(daty) >= 5L * okres_sezonowy)
  h_wew <- 12L
  ucz_wew <- dplyr::filter(ucz, data %in% head(daty, -h_wew))
  test_wew <- dplyr::filter(ucz, data %in% tail(daty, h_wew))

  # --- 2. Modele na wcześniejszych obserwacjach -------------
  wew <- rolling_dopasuj_okno(ucz_wew, test_wew, z_resztami = FALSE)
  rzeczywiste <- z_panelami(test_wew) |>
    dplyr::transmute(id_wezla, data, rzeczywiste = mld_usd)
  wyniki <- wew$prognozy |>
    dplyr::left_join(rzeczywiste, by = c("id_wezla", "data")) |>
    dplyr::group_by(id_wezla, model) |>
    dplyr::summarise(
      RMSE = sqrt(mean((rzeczywiste - prognoza)^2)),
      .groups = "drop"
    ) |>
    dplyr::mutate(kolejnosc = match(model, rolling_modele)) |>
    dplyr::arrange(id_wezla, RMSE, kolejnosc)
  # --- 3. Jedna rodzina na węzeł -----------------------------
  wyb <- wyniki |>
    dplyr::group_by(id_wezla) |>
    dplyr::slice_head(n = 1L) |>
    dplyr::ungroup() |>
    dplyr::select(id_wezla, model, RMSE_wewnetrzne = RMSE)
  stopifnot(nrow(wyb) == nrow(uzg2_meta),
            !anyDuplicated(wyb$id_wezla),
            all(is.finite(wyb$RMSE_wewnetrzne)))
  wyb
}


# ===== ORYGINALNY CHUNK: rolling-funkcje-uzgadniania (linia 5900) =====
# ============================================================
# rolling_macierz_reszt() — reszty jednej rodziny lub MIX
# ============================================================
#' Tworzy macierz błędów w kolejności 10 węzłów macierzy S.
#' @param reszty Ramka z id_wezla, data, model, blad.
#' @param model Nazwa jednolitej rodziny lub NULL dla MIX.
#' @param wybrane Tabela wyboru id_wezla/model w wariancie MIX.
#' @return Macierz błędów w mld USD, z kompletnymi wspólnymi datami.
#' @details Pierwsze brakujące reszty usuwa identycznie dla wszystkich węzłów.
#' @examples # rolling_macierz_reszt(reszty, model = "ARIMA")
rolling_macierz_reszt <- function(reszty, model = NULL, wybrane = NULL) {
  # --- 1. Wybór rodziny -------------------------------------
  if (is.null(wybrane)) {
    stopifnot(length(model) == 1L, model %in% rolling_modele)
    d <- dplyr::filter(reszty, .data$model == .env$model)
  } else {
    stopifnot(nrow(wybrane) == nrow(uzg2_meta),
              !anyDuplicated(wybrane$id_wezla))
    d <- dplyr::inner_join(reszty, wybrane, by = c("id_wezla", "model"))
  }
  # --- 2. Identyczne daty i uporządkowane kolumny ----------
  stopifnot(!anyDuplicated(d[c("id_wezla", "data")]))
  szerokie <- d |>
    dplyr::mutate(kolumna = paste0("id_", id_wezla)) |>
    dplyr::select(data, kolumna, blad) |>
    tidyr::pivot_wider(names_from = kolumna, values_from = blad) |>
    dplyr::arrange(data)
  kolumny <- paste0("id_", uzg2_meta$id_wezla)
  stopifnot(all(kolumny %in% names(szerokie)))
  E <- as.matrix(szerokie[, kolumny, drop = FALSE])
  E <- E[stats::complete.cases(E) &
           apply(E, 1, function(w) all(is.finite(w))), , drop = FALSE]
  stopifnot(nrow(E) >= ncol(E) + 3L)
  E
}

# ============================================================
# rolling_mianowniki() — MASE i RMSSE dla każdego okna
# ============================================================
#' Oblicza sezonowe mianowniki metryk tylko z bieżącego treningu.
#' @param ucz Lokalny hierarchiczny tsibble.
#' @return Tabela id_wezla, mianownik_mase i mianownik_rmsse.
#' @details RMSSE wykorzystuje średnią kwadratów różnic z lagiem 12.
#' @examples # rolling_mianowniki(fragment_treningu)
rolling_mianowniki <- function(ucz) {
  dane <- z_panelami(ucz) |>
    dplyr::arrange(id_wezla, data) |>
    dplyr::group_by(id_wezla) |>
    dplyr::summarise(
      mianownik_mase = mean(abs(diff(mld_usd, lag = okres_sezonowy))),
      mianownik_rmsse = mean(diff(mld_usd, lag = okres_sezonowy)^2),
      .groups = "drop"
    )
  stopifnot(nrow(dane) == nrow(uzg2_meta),
            all(is.finite(dane$mianownik_mase)),
            all(is.finite(dane$mianownik_rmsse)),
            all(dane$mianownik_mase > 0),
            all(dane$mianownik_rmsse > 0))
  dane
}

# ============================================================
# rolling_jeden_poczatek() — wszystkie rodziny i metody
# ============================================================
#' Prognozuje, uzgadnia i sprawdza jeden punkt rolling-origin.
#' @param n_trening Liczba pierwszych miesięcy pierwotnego treningu.
#' @return Lista: prognozy, mianowniki, wybór MIX, diagnostyka.
#' @details Nie wykorzystuje żadnej obserwacji z końcowej walidacji.
#' @examples # rolling_jeden_poczatek(rolling_punkty[1])
rolling_jeden_poczatek <- function(n_trening) {
  # --- 1. Chronologiczny punkt startowy ---------------------
  stopifnot(n_trening %in% rolling_punkty)
  daty_ucz <- daty_trening[seq_len(n_trening)]
  indeks_przyszlosci <- seq.int(
    n_trening + 1L,
    n_trening + rolling_ustawienia$maksimum_horyzontu
  )
  daty_przyszle <- daty_trening[indeks_przyszlosci]
  ucz <- dplyr::filter(trening, data %in% daty_ucz)
  przyszle <- dplyr::filter(trening, data %in% daty_przyszle)
  dzien_poczatku <- as.Date(max(daty_ucz))
  stopifnot(max(daty_ucz) < min(daty_przyszle),
            max(daty_przyszle) <= max(daty_trening))

  # --- 2. Wszystkie modele i wybór MIX ----------------------
  dopasowanie <- rolling_dopasuj_okno(ucz, przyszle, z_resztami = TRUE)
  wyb <- if (rolling_ustawienia$oblicz_mix) rolling_wybierz_modele(ucz) else NULL
  prog <- dopasowanie$prognozy
  if (!is.null(wyb)) {
    prog_mix <- prog |>
      dplyr::inner_join(
        dplyr::select(wyb, id_wezla, model),
        by = c("id_wezla", "model")
      ) |>
      dplyr::mutate(model = "MIX")
    stopifnot(nrow(prog_mix) == nrow(przyszle))
    prog <- dplyr::bind_rows(prog, prog_mix)
  }
  stopifnot(nrow(prog) == nrow(przyszle) * length(rolling_rodziny))

  # --- 3. Wagi i udziały tylko z lokalnego treningu ---------
  hist_dane <- z_panelami(ucz) |>
    dplyr::group_by(id_wezla) |>
    dplyr::summarise(suma = sum(mld_usd), .groups = "drop")
  hist <- hist_dane$suma[match(uzg2_meta$id_wezla, hist_dane$id_wezla)]
  stopifnot(length(hist) == nrow(uzg2_meta), all(is.finite(hist)))
  wagi <- list()
  diag_wagi <- list()
  for (rodz in rolling_rodziny) {
    E <- if (rodz == "MIX") {
      rolling_macierz_reszt(dopasowanie$reszty,
                           wybrane = dplyr::select(wyb, id_wezla, model))
    } else {
      rolling_macierz_reszt(dopasowanie$reszty, model = rodz)
    }
    w <- macierze_wag(E, uzg2_S)
    wagi[[rodz]] <- w$wagi
    diag_wagi[[rodz]] <- tibble::tibble(
      n_trening = n_trening, rodzina = rodz,
      liczba_reszt = w$n_reszt, ridge = w$ridge
    )
  }

  # --- 4. Uzgodnienia dla 12 miesięcy i wszystkich rodzin ---
  wyniki <- vector("list", length(rolling_rodziny) *
                     length(daty_przyszle) * length(uzg2_metody))
  licznik <- 0L
  for (rodz in rolling_rodziny) {
    for (krok in seq_along(daty_przyszle)) {
      mies <- daty_przyszle[krok]
      d <- dplyr::filter(prog, model == rodz, data == mies)
      stopifnot(nrow(d) == nrow(uzg2_meta))
      y <- d$prognoza[match(uzg2_meta$id_wezla, d$id_wezla)]
      stopifnot(length(y) == nrow(uzg2_meta), all(is.finite(y)))
      for (met in uzg2_metody) {
        awaria <- 0L
        if (met == "BASE") {
          uzg <- y
        } else if (met %in% c("BU", "TD-H", "TD-P", "MO-H", "MO-P")) {
          r <- uzgodnij_proporcjami(y, hist, uzg2_meta, met)
          uzg <- r$prognoza
          awaria <- r$awaryjne
        } else {
          uzg <- projekcja_mint(y, uzg2_S, wagi[[rodz]][[met]])
        }
        if (met != "BASE") {
          rozbieznosc <- niespojnosc_hierarchii(uzg, uzg2_S, uzg2_meta)
          stopifnot(rozbieznosc <= uzg2_tol * max(1, max(abs(uzg))))
        }
        licznik <- licznik + 1L
        wyniki[[licznik]] <- tibble::tibble(
          n_trening = n_trening, poczatek = dzien_poczatku,
          id_wezla = uzg2_meta$id_wezla, data = mies,
          krok = as.integer(krok), rodzina = rodz, metoda = met,
          prognoza = as.numeric(uzg), awaryjne_podzialy = awaria
        )
      }
    }
  }
  dane_prognoz <- dplyr::bind_rows(wyniki)
  stopifnot(
    length(wyniki) == licznik,
    nrow(dane_prognoz) == nrow(przyszle) *
      length(rolling_rodziny) * length(uzg2_metody),
    !anyDuplicated(dane_prognoz[c(
      "n_trening", "id_wezla", "data", "rodzina", "metoda"
    )]),
    all(is.finite(dane_prognoz$prognoza))
  )
  list(
    prognozy = dane_prognoz,
    mianowniki = dplyr::mutate(rolling_mianowniki(ucz), n_trening = n_trening),
    wybrane = if (!is.null(wyb)) dplyr::mutate(wyb, n_trening = n_trening) else NULL,
    wybor_skali = dplyr::mutate(dopasowanie$wybor_skali, n_trening = n_trening),
    diagnostyka = dplyr::bind_rows(diag_wagi)
  )
}


# ===== ORYGINALNY CHUNK: rolling-obliczenia (linia 6088) =====
# ============================================================
# WYKONANIE — każda iteracja używa własnej historii i parametrów
# ============================================================
# Każdy punkt startowy ma własny RDS: w razie przerwania wznawiamy bez
# przeliczania zakończonych okien; podpis zawiera hash kodu i zależności.
dir.create(file.path("cache", "rolling"), recursive = TRUE, showWarnings = FALSE)
rolling_wyniki_okien <- lapply(rolling_punkty, function(poczatek) {
  message("[ROLLING] ", poczatek, "/", max(rolling_punkty))
  plik_okna <- file.path(
    "cache", "rolling", sprintf("origin_%03d.rds", as.integer(poczatek))
  )
  podpis_okna <- paste0(.etap_podpis, "|origin=", as.integer(poczatek))
  if (file.exists(plik_okna)) {
    poprzedni <- tryCatch(readRDS(plik_okna), error = function(e) NULL)
    if (is.list(poprzedni) && identical(poprzedni$podpis, podpis_okna)) {
      return(poprzedni$wynik)
    }
  }
  wynik <- rolling_jeden_poczatek(poczatek)
  plik_tymczasowy <- tempfile(tmpdir = dirname(plik_okna), fileext = ".rds")
  saveRDS(list(podpis = podpis_okna, wynik = wynik), plik_tymczasowy)
  if (file.exists(plik_okna)) unlink(plik_okna)
  if (!file.rename(plik_tymczasowy, plik_okna)) {
    stop("Nie udało się zapisać punktu rolling-origin: ", plik_okna)
  }
  wynik
})
rolling_prognozy <- dplyr::bind_rows(lapply(rolling_wyniki_okien, `[[`, "prognozy"))
rolling_mianowniki_wszystkie <- dplyr::bind_rows(
  lapply(rolling_wyniki_okien, `[[`, "mianowniki")
)
rolling_wybrane_modele <- dplyr::bind_rows(
  lapply(rolling_wyniki_okien, `[[`, "wybrane")
)
rolling_wybory_skali <- dplyr::bind_rows(
  lapply(rolling_wyniki_okien, `[[`, "wybor_skali")
)
rolling_diagnostyka <- dplyr::bind_rows(
  lapply(rolling_wyniki_okien, `[[`, "diagnostyka")
)
# --- 1. Walidacja bez przecieku informacji ------------------
stopifnot(
  nrow(rolling_prognozy) == length(rolling_punkty) *
    nrow(uzg2_meta) * rolling_ustawienia$maksimum_horyzontu *
    length(rolling_rodziny) * length(uzg2_metody),
  setequal(rolling_prognozy$rodzina, rolling_rodziny),
  nrow(rolling_wybory_skali) == length(rolling_punkty) * 2L * nrow(uzg2_meta),
  all(as.Date(rolling_prognozy$data) > rolling_prognozy$poczatek),
  all(as.Date(rolling_prognozy$data) <= as.Date(max(daty_trening))),
  setequal(sort(unique(rolling_prognozy$krok)),
           seq_len(rolling_ustawienia$maksimum_horyzontu))
)
# --- 2. Każda prognoza do odpowiedniej obserwacji ----------
rolling_dane_obserwowane <- z_panelami(trening) |>
  dplyr::select(id_wezla, data, rzeczywiste = mld_usd)
rolling_bledy <- rolling_prognozy |>
  dplyr::left_join(rolling_dane_obserwowane, by = c("id_wezla", "data")) |>
  dplyr::left_join(
    rolling_mianowniki_wszystkie, by = c("n_trening", "id_wezla")
  ) |>
  dplyr::mutate(
    blad = rzeczywiste - prognoza,
    blad_skalowany = abs(blad) / mianownik_mase,
    blad_kwadrat_skalowany = blad^2 / mianownik_rmsse
  )
stopifnot(
  all(is.finite(rolling_bledy$rzeczywiste)),
  all(is.finite(rolling_bledy$blad)),
  all(is.finite(rolling_bledy$blad_skalowany)),
  all(is.finite(rolling_bledy$blad_kwadrat_skalowany))
)
# --- 3. Błędy skumulowane do H = 3, 6 i 12 -----------------
rolling_miary_wezel <- dplyr::bind_rows(lapply(
  rolling_ustawienia$horyzonty,
  function(H) {
    rolling_bledy |>
      dplyr::filter(krok <= H) |>
      dplyr::group_by(id_wezla, rodzina, metoda) |>
      dplyr::summarise(
        MAE = mean(abs(blad)), RMSE = sqrt(mean(blad^2)),
        MASE = mean(blad_skalowany),
        RMSSE = sqrt(mean(blad_kwadrat_skalowany)),
        liczba_bledow = dplyr::n(),
        liczba_poczatkow = dplyr::n_distinct(n_trening),
        .groups = "drop"
      ) |>
      dplyr::mutate(horyzont = H)
  }
)) |>
  dplyr::left_join(dplyr::select(uzg2_meta, id_wezla, wezel, poziom),
                   by = "id_wezla")
# --- 4. Ocena dokładnie w krokach 3/6/12 -------------------
rolling_miary_krok <- rolling_bledy |>
  dplyr::filter(krok %in% rolling_ustawienia$horyzonty) |>
  dplyr::group_by(id_wezla, rodzina, metoda, krok) |>
  dplyr::summarise(
    MAE = mean(abs(blad)), RMSE = sqrt(mean(blad^2)),
    MASE = mean(blad_skalowany),
    RMSSE = sqrt(mean(blad_kwadrat_skalowany)),
    .groups = "drop"
  ) |>
  dplyr::left_join(dplyr::select(uzg2_meta, id_wezla, wezel, poziom),
                   by = "id_wezla")
# --- 5. Średnia opisowa po dziesięciu węzłach --------------
rolling_podsumowanie <- rolling_miary_wezel |>
  dplyr::group_by(horyzont, rodzina, metoda) |>
  dplyr::summarise(
    MASE = mean(MASE), RMSSE = mean(RMSSE),
    `Średnie MAE` = mean(MAE), `Średnie RMSE` = mean(RMSE),
    .groups = "drop"
  )
rolling_podsumowanie_krok <- rolling_miary_krok |>
  dplyr::group_by(krok, rodzina, metoda) |>
  dplyr::summarise(
    MASE = mean(MASE), RMSSE = mean(RMSSE),
    `Średnie RMSE` = mean(RMSE), .groups = "drop"
  )
stopifnot(
  nrow(rolling_miary_wezel) == length(rolling_rodziny) *
    length(uzg2_metody) * length(rolling_ustawienia$horyzonty) * nrow(uzg2_meta),
  all(is.finite(rolling_miary_wezel$MAE)),
  all(is.finite(rolling_miary_wezel$RMSE)),
  all(is.finite(rolling_miary_wezel$MASE)),
  all(is.finite(rolling_miary_wezel$RMSSE))
)
