# 05_uzgadnianie: prognozy spójne oraz ich ocena.
# Zasada: NIE rysuje i NIE generuje tabel w PDF. Wyniki zapisuje zewnętrzny runner.
# Prognozy bazowe i reszty pochodzą z dopasowań przeprowadzonych w module 03.

# ===== ORYGINALNY CHUNK: uzg2-konfiguracja (linia 4820) =====
# ============================================================
# KONFIGURACJA — metody, metryki, kolejność węzłów, zależności
# ============================================================
if (!requireNamespace("corpcor", quietly = TRUE)) {
  stop("Brakuje pakietu corpcor: install.packages('corpcor').")
}
uzg2_metody <- c(
  "BASE", "BU", "TD-H", "TD-P", "MO-H", "MO-P",
  "OLS", "WLS-Var", "WLS-Struct", "MinT-Sample", "MinT-Shrink"
)
uzg2_rodziny <- c("Naive", "SNaive", "ETS", "ARIMA", "ETS_BC", "ARIMA_BC", "MIX")
uzg2_tol <- 1e-7
uzg2_meta <- wezly |>
  tibble::as_tibble() |>
  dplyr::transmute(
    id_wezla, wezel,
    poziom = as.character(poziom),
    grupa = as.character(grupa), panel
  ) |>
  dplyr::arrange(match(poziom, c("Ogółem", "Grupy", "Kategorie")),
                 grupa, id_wezla)
stopifnot(
  nrow(uzg2_meta) == 10L,
  sum(uzg2_meta$poziom == "Kategorie") == 7L,
  !anyDuplicated(uzg2_meta$id_wezla)
)


# ===== ORYGINALNY CHUNK: uzg2-funkcje-macierze (linia 4849) =====
# ============================================================
# macierz_sumujaca() — jedna definicja hierarchii dla każdej metody
# ============================================================
#' Buduje macierz S dla hierarchii 1 → 2 → 7.
#' @param meta Dane węzłów z polami id_wezla, poziom i grupa.
#' @return Macierz o wierszach w kolejności meta i kolumnach kategorii.
#' @details Nie modyfikuje danych; kontroluje każdą kolumnę S.
#' @examples macierz_sumujaca(uzg2_meta)
macierz_sumujaca <- function(meta) {
  # --- 1. Walidacja -----------------------------------------
  stopifnot(nrow(meta) == 10L, all(c("poziom", "grupa", "id_wezla") %in% names(meta)))
  dol <- which(meta$poziom == "Kategorie")
  gora <- which(meta$poziom == "Ogółem")
  grupy <- which(meta$poziom == "Grupy")
  stopifnot(length(dol) == 7L, length(gora) == 1L, length(grupy) == 2L)
  # --- 2. Macierz i indeksy ---------------------------------
  S <- matrix(0, nrow(meta), length(dol),
              dimnames = list(as.character(meta$id_wezla),
                              as.character(meta$id_wezla[dol])))
  S[gora, ] <- 1
  for (j in seq_along(dol)) {
    S[dol[j], j] <- 1
    rodzic <- which(meta$poziom == "Grupy" & meta$grupa == meta$grupa[dol[j]])
    stopifnot(length(rodzic) == 1L)
    S[rodzic, j] <- 1
  }
  # --- 3. Kontrola ------------------------------------------
  stopifnot(all(colSums(S[grupy, , drop = FALSE]) == 1),
            identical(unname(S[dol, , drop = FALSE]), unname(diag(length(dol)))))
  S
}

#' Oblicza największą niespójność prognoz agregatów.
#' @param y Wektor 10 prognoz w kolejności meta.
#' @param S Macierz sumująca.
#' @param meta Metadane w tej samej kolejności co wiersze S.
#' @return Największa wartość bezwzględna różnicy sum.
#' @details Suma kategorii jest sprawdzana względem wszystkich agregatów.
#' @examples # niespojnosc_hierarchii(y, S, uzg2_meta)
niespojnosc_hierarchii <- function(y, S, meta) {
  dol <- which(meta$poziom == "Kategorie")
  max(abs(as.numeric(S %*% y[dol]) - y))
}

uzg2_S <- macierz_sumujaca(uzg2_meta)
uzg2_trening <- z_panelami(trening) |>
  dplyr::select(id_wezla, data, mld_usd)
uzg2_walidacja <- z_panelami(walidacja) |>
  dplyr::select(id_wezla, data, mld_usd)

# Weryfikujemy addytywność faktycznych obserwacji treningowych.
uzg2_spojnosc_danych <- uzg2_trening |>
  dplyr::group_by(data) |>
  dplyr::summarise(
    niespojnosc = niespojnosc_hierarchii(
      mld_usd[match(uzg2_meta$id_wezla, id_wezla)], uzg2_S, uzg2_meta
    ),
    skala = max(1, max(abs(mld_usd))), .groups = "drop"
  )
stopifnot(all(uzg2_spojnosc_danych$niespojnosc <= uzg2_tol * uzg2_spojnosc_danych$skala))


# ===== ORYGINALNY CHUNK: uzg2-funkcje-metody (linia 4912) =====
# ============================================================
# udzialy_uzgadniania() — H lub P; dopuszczamy udziały ze znakiem
# ============================================================
#' Normalizuje wagi rozdziału prognozy rodzica.
#' @param wartosci Wagi z prognoz (P) lub historii (H).
#' @param awaryjne Stałe wagi historyczne używane przy sumie bliskiej 0.
#' @return Lista: udzialy i czy_awaryjne.
#' @details Nie wymusza nieujemności; zachowuje sumę udziałów równą jeden.
#' @examples udzialy_uzgadniania(c(2, 1), c(3, 3))
udzialy_uzgadniania <- function(wartosci, awaryjne) {
  # --- 1. Walidacja -----------------------------------------
  stopifnot(length(wartosci) == length(awaryjne),
            all(is.finite(wartosci)), all(is.finite(awaryjne)))
  prog <- function(x) 1e-10 * max(1, sum(abs(x)))
  # --- 2. Procedura awaryjna --------------------------------
  awaria <- abs(sum(wartosci)) <= prog(wartosci)
  if (awaria) wartosci <- awaryjne
  if (abs(sum(wartosci)) <= prog(wartosci)) {
    stop("Nie da się uzgodnić udziałów: suma wag historycznych bliska zeru.")
  }
  # --- 3. Wynik ---------------------------------------------
  list(udzialy = wartosci / sum(wartosci), czy_awaryjne = as.integer(awaria))
}

#' Uzgadnia wektor prognoz metodami BU, TD-H/P i MO-H/P.
#' @param bazowe Wektor prognoz w kolejności meta.
#' @param historia Sumy obserwacji treningowych w kolejności meta.
#' @param meta Metadane 10 węzłów.
#' @param metoda Jedna z metod BU, TD-H, TD-P, MO-H, MO-P.
#' @return Lista: prognoza i liczba awaryjnych podziałów P.
#' @details TD-P/MO-P obliczają udziały osobno dla każdej daty.
#' @examples # uzgodnij_proporcjami(y, historia, uzg2_meta, "BU")
uzgodnij_proporcjami <- function(bazowe, historia, meta, metoda) {
  # --- 1. Walidacja -----------------------------------------
  stopifnot(length(bazowe) == nrow(meta), length(historia) == nrow(meta),
            all(is.finite(bazowe)), all(is.finite(historia)),
            metoda %in% c("BU", "TD-H", "TD-P", "MO-H", "MO-P"))
  gora <- which(meta$poziom == "Ogółem")
  grupy <- which(meta$poziom == "Grupy")
  out <- bazowe
  awaryjne <- 0L
  # --- 2. Podział od ogółem do grup (TD) ---------------------
  if (startsWith(metoda, "TD")) {
    wagi <- if (endsWith(metoda, "H")) historia[grupy] else bazowe[grupy]
    u <- udzialy_uzgadniania(wagi, historia[grupy])
    awaryjne <- awaryjne + u$czy_awaryjne
    out[grupy] <- bazowe[gora] * u$udzialy
  }
  # --- 3. Kategorie i sumy (BU/TD/MO) ------------------------
  for (g in grupy) {
    dzieci <- which(meta$poziom == "Kategorie" & meta$grupa == meta$grupa[g])
    stopifnot(length(dzieci) >= 1L)
    if (metoda == "BU") {
      out[g] <- sum(bazowe[dzieci])
    } else {
      wagi <- if (endsWith(metoda, "H")) historia[dzieci] else bazowe[dzieci]
      u <- udzialy_uzgadniania(wagi, historia[dzieci])
      awaryjne <- awaryjne + u$czy_awaryjne
      out[dzieci] <- out[g] * u$udzialy
    }
  }
  out[gora] <- sum(out[grupy])
  # --- 4. Wynik ---------------------------------------------
  list(prognoza = as.numeric(out), awaryjne = awaryjne)
}

#' Uzgadnia prognozy poprzez projekcję MinT z zadaną macierzą W.
#' @param y Wektor prognoz wszystkich węzłów w kolejności S.
#' @param S Macierz 10x7.
#' @param W Macierz wag, symetryczna dodatnio określona.
#' @return Wektor uzgodnionych prognoz w oryginalnej skali.
#' @details Implementuje równanie (10.8) FPP2; rozwiązuje układy liniowe.
#' @examples # projekcja_mint(y, uzg2_S, diag(10))
projekcja_mint <- function(y, S, W) {
  # --- 1. Kontrola ------------------------------------------
  stopifnot(length(y) == nrow(S), all(is.finite(y)),
            nrow(W) == nrow(S), ncol(W) == nrow(S),
            all(is.finite(W)))
  # --- 2. Algebra bez jawnego wyznaczania macierzy odwrotnej --
  WS <- solve(W, S)
  G <- solve(crossprod(S, WS), t(WS))
  as.numeric(S %*% G %*% y)
}

#' Szacuje macierze W dla OLS, WLS i MinT.
#' @param E Macierz reszt: wiersze=daty, kolumny=węzły w kolejności S.
#' @param S Macierz sumująca.
#' @return Lista macierzy oraz wielkość korekty ridge (tylko Sample).
#' @details Wariant Sample regularizujemy wyłącznie przy osobliwości.
#' @examples # macierze_wag(E, uzg2_S)
macierze_wag <- function(E, S) {
  # --- 1. Walidacja -----------------------------------------
  stopifnot(is.matrix(E), ncol(E) == nrow(S), nrow(E) >= ncol(E) + 3L,
            all(is.finite(E)))
  W1 <- stats::cov(E)
  wariancje <- diag(W1)
  if (any(!is.finite(wariancje)) || any(wariancje <= 0)) {
    stop("WLS/MinT: zerowa lub niepoprawna wariancja reszt w co najmniej jednym węźle.")
  }
  # --- 2. Sample: tylko konieczna stabilizacja numeryczna -----
  ev <- eigen(W1, symmetric = TRUE, only.values = TRUE)$values
  eps <- max(wariancje) * 1e-8
  ridge <- if (min(ev) < eps) eps - min(ev) else 0
  W_sample <- W1 + diag(ridge, nrow(W1))
  # --- 3. Shrinkage do macierzy diagonalnej ------------------
  W_shrink <- corpcor::cov.shrink(E, lambda.var = 0, verbose = FALSE)
  # --- 4. Wszystkie warianty --------------------------------
  W <- list(
    OLS = diag(nrow(S)),
    `WLS-Var` = diag(wariancje),
    `WLS-Struct` = diag(rowSums(S)),
    `MinT-Sample` = W_sample,
    `MinT-Shrink` = W_shrink
  )
  stopifnot(all(vapply(W, function(x) min(eigen(x, symmetric = TRUE,
                            only.values = TRUE)$values) > 0, logical(1))))
  list(wagi = W, ridge = ridge, n_reszt = nrow(E), lambda_shrink = attr(W_shrink, "lambda"))
}


# ===== ORYGINALNY CHUNK: uzg2-prognozy-wejsciowe (linia 5033) =====
# ============================================================
# PROGNOZY WEJŚCIOWE — sześć rodzin, jedna skala mld USD
# ============================================================
uzg2_base <- prognozy_bazowe |>
  select(id_wezla, data, model, prognoza)
uzg2_bc <- bc_kandydaci |>
  filter(bc) |>
  transmute(id_wezla, data, model = paste0(model, "_BC"), prognoza)
uzg2_jednolite <- bind_rows(uzg2_base, uzg2_bc)
stopifnot(
  !anyDuplicated(uzg2_jednolite[c("id_wezla", "data", "model")]),
  nrow(uzg2_jednolite) == nrow(walidacja) * 6L,
  setequal(unique(uzg2_jednolite$model), uzg2_rodziny[1:6]),
  all(is.finite(uzg2_jednolite$prognoza))
)

# Kandydaci dla osobnego eksperymentu MIX zachowują oba warianty skali.
nazwa_wariantu_05 <- function(model, bc) if_else(bc, paste0(model, "_BC"), model)
uzg2_kandydaci <- bc_kandydaci |>
  transmute(id_wezla, data, model = nazwa_wariantu_05(model, bc), prognoza)

# Historyczne sumy dla udziałów H: tylko pierwotny trening.
uzg2_suma <- uzg2_trening |>
  dplyr::group_by(id_wezla) |>
  dplyr::summarise(suma = sum(mld_usd), .groups = "drop")
uzg2_hist <- uzg2_suma$suma[match(uzg2_meta$id_wezla, uzg2_suma$id_wezla)]
stopifnot(all(is.finite(uzg2_hist)),
          niespojnosc_hierarchii(uzg2_hist, uzg2_S, uzg2_meta) <=
            uzg2_tol * max(1, max(abs(uzg2_hist))))


# ===== ORYGINALNY CHUNK: uzg2-reszty-szesc-modeli (linia 5059) =====
# ============================================================
# RESZTY JEDNOKROKOWE (mld USD) — wyłącznie dane treningowe
# ============================================================
# Reszty z tych samych modeli, które wygenerowały używane prognozy.
uzg2_reszty_kandydatow <- bc_reszty_kandydatow |>
  transmute(id_wezla, data, model = nazwa_wariantu_05(model, bc), blad)
uzg2_reszty <- bind_rows(
  semi_join(bc_reszty_kandydatow, bc_plan, by = c("id_wezla", "model", "bc")),
  bc_reszty_kandydatow |> filter(bc) |> mutate(model = nazwa_wariantu_05(model, bc))
) |> select(id_wezla, data, model, blad)
stopifnot(!anyDuplicated(uzg2_reszty[c("id_wezla", "data", "model")]))

#' Przygotowuje kompletną macierz reszt jednego modelu (lub MIX).
#' @param model Nazwa modelu bazowego.
#' @param wybrane Opcjonalna tabela id_wezla/model dla modeli mieszanych.
#' @return Macierz z datami w atrybucie i kolumnami w kolejności uzg2_meta.
#' @details Początkowe NA (np. SNaive) są pomijane wspólnie dla 10 węzłów.
#' @examples # macierz_reszt("ETS")
macierz_reszt <- function(model = NULL, wybrane = NULL) {
  # --- 1. Wybór reszt ---------------------------------------
  if (is.null(wybrane)) {
    stopifnot(length(model) == 1L, model %in% uzg2_rodziny[1:6])
    d <- dplyr::filter(uzg2_reszty, .data$model == .env$model)
  } else {
    stopifnot(nrow(wybrane) == nrow(uzg2_meta),
              !anyDuplicated(wybrane$id_wezla))
    d <- dplyr::inner_join(uzg2_reszty_kandydatow, wybrane,
                           by = c("id_wezla", "model"))
  }
  # --- 2. Jedna obserwacja na miesiąc i węzeł --------------
  stopifnot(!anyDuplicated(d[c("data", "id_wezla")]))
  wide <- d |>
    dplyr::mutate(kolumna = paste0("id_", id_wezla)) |>
    dplyr::select(data, kolumna, blad) |>
    tidyr::pivot_wider(names_from = kolumna, values_from = blad) |>
    dplyr::arrange(data)
  kolumny <- paste0("id_", uzg2_meta$id_wezla)
  stopifnot(all(kolumny %in% names(wide)))
  E <- as.matrix(wide[, kolumny, drop = FALSE])
  poprawne <- stats::complete.cases(E) & apply(E, 1, function(x) all(is.finite(x)))
  E <- E[poprawne, , drop = FALSE]
  if (nrow(E) < ncol(E) + 3L) stop("Za mało kompletnych reszt do estymacji MinT.")
  E
}


# ===== ORYGINALNY CHUNK: uzg2-wybor-wewnetrzny (linia 5134) =====
# ============================================================
# CHRONOLOGICZNA WALIDACJA WEWNĘTRZNA — wybór per węzeł
# ============================================================
uzg2_wew_ocena <- bc_walidacja |>
  mutate(model = nazwa_wariantu_05(model, bc)) |>
  group_by(id_wezla, model) |>
  summarise(RMSE = sqrt(mean(blad^2)), .groups = "drop") |>
  mutate(porzadek = match(model, uzg2_rodziny)) |>
  arrange(id_wezla, RMSE, porzadek)
uzg2_wybrane <- uzg2_wew_ocena |>
  dplyr::group_by(id_wezla) |>
  dplyr::slice_head(n = 1) |>
  dplyr::ungroup() |>
  dplyr::select(id_wezla, model, RMSE_wewnetrzny = RMSE)
stopifnot(nrow(uzg2_wybrane) == 10L, !anyDuplicated(uzg2_wybrane$id_wezla))

# 4. Z pełnego treningu wykorzystujemy już dopasowane modele.
uzg2_mix <- uzg2_kandydaci |>
  dplyr::inner_join(dplyr::select(uzg2_wybrane, id_wezla, model),
                    by = c("id_wezla", "model")) |>
  dplyr::mutate(model = "MIX")
stopifnot(nrow(uzg2_mix) == nrow(walidacja))
uzg2_prognozy_wszystkie <- dplyr::bind_rows(uzg2_jednolite, uzg2_mix)


# ===== ORYGINALNY CHUNK: uzg2-obliczenia (linia 5262) =====
# ============================================================
# UZGADNIANIE — sześć modeli jednolitych + MIX, 11 wariantów
# ============================================================
uzg2_wagi <- list()
uzg2_diagnostyka_wag <- list()
for (rodzina in uzg2_rodziny) {
  E <- if (rodzina == "MIX") {
    macierz_reszt(wybrane = dplyr::select(uzg2_wybrane, id_wezla, model))
  } else {
    macierz_reszt(model = rodzina)
  }
  wynik <- macierze_wag(E, uzg2_S)
  uzg2_wagi[[rodzina]] <- wynik$wagi
  uzg2_diagnostyka_wag[[rodzina]] <- tibble::tibble(
    Rodzina = rodzina, `Liczba reszt` = wynik$n_reszt,
    `Ridge Sample` = wynik$ridge,
    `Lambda Shrink` = wynik$lambda_shrink
  )
}
uzg2_diagnostyka_wag <- dplyr::bind_rows(uzg2_diagnostyka_wag)

uzg2_wyniki <- list()
uzg2_k <- 0L
for (rodzina in uzg2_rodziny) {
  for (numer_miesiaca in seq_along(daty_walidacji)) {
    dzien <- daty_walidacji[numer_miesiaca]
    fragment <- dplyr::filter(uzg2_prognozy_wszystkie,
                              model == rodzina, data == dzien)
    stopifnot(nrow(fragment) == nrow(uzg2_meta))
    y <- fragment$prognoza[match(uzg2_meta$id_wezla, fragment$id_wezla)]
    stopifnot(all(is.finite(y)))
    for (metoda in uzg2_metody) {
      awaryjne <- 0L
      if (metoda == "BASE") {
        wynik <- y
      } else if (metoda %in% c("BU", "TD-H", "TD-P", "MO-H", "MO-P")) {
        r <- uzgodnij_proporcjami(y, uzg2_hist, uzg2_meta, metoda)
        wynik <- r$prognoza
        awaryjne <- r$awaryjne
      } else {
        wynik <- projekcja_mint(y, uzg2_S, uzg2_wagi[[rodzina]][[metoda]])
      }
      uzg2_k <- uzg2_k + 1L
      uzg2_wyniki[[uzg2_k]] <- tibble::tibble(
        id_wezla = uzg2_meta$id_wezla,
        data = dzien, rodzina = rodzina, metoda = metoda,
        prognoza = wynik, awaryjne_podzialy = awaryjne
      )
    }
  }
}
uzg2_prognozy <- dplyr::bind_rows(uzg2_wyniki)
stopifnot(
  nrow(uzg2_prognozy) == nrow(walidacja) * length(uzg2_rodziny) * length(uzg2_metody),
  !anyDuplicated(uzg2_prognozy[c("id_wezla", "data", "rodzina", "metoda")]),
  all(is.finite(uzg2_prognozy$prognoza))
)

# Spójność: 7 kategorii musi sumować się do agregatów przy każdej dacie.
uzg2_kontrola <- uzg2_prognozy |>
  dplyr::group_by(rodzina, metoda, data) |>
  dplyr::summarise(
    max_rozbieznosc = niespojnosc_hierarchii(
      prognoza[match(uzg2_meta$id_wezla, id_wezla)], uzg2_S, uzg2_meta
    ),
    skala = max(1, max(abs(prognoza))),
    awaryjne = max(awaryjne_podzialy), .groups = "drop"
  ) |>
  dplyr::mutate(spojne = max_rozbieznosc <= uzg2_tol * skala)
stopifnot(all(uzg2_kontrola$spojne[uzg2_kontrola$metoda != "BASE"]))


# ===== ORYGINALNY CHUNK: uzg2-metryki-dane (linia 5369) =====
# ============================================================
# METRYKI — porównanie na wspólnym zewnętrznym zbiorze walidacyjnym
# ============================================================
uzg2_miary <- uzg2_prognozy |>
  dplyr::left_join(uzg2_walidacja, by = c("id_wezla", "data")) |>
  dplyr::left_join(mianowniki_bazowe, by = "id_wezla") |>
  dplyr::mutate(blad = mld_usd - prognoza) |>
  dplyr::group_by(id_wezla, rodzina, metoda) |>
  dplyr::summarise(
    MAE = mean(abs(blad)), RMSE = sqrt(mean(blad^2)),
    MASE = mean(abs(blad)) / dplyr::first(mianownik_mase),
    RMSSE = sqrt(mean(blad^2) / dplyr::first(mianownik_rmsse)),
    .groups = "drop"
  ) |>
  dplyr::left_join(dplyr::select(uzg2_meta, id_wezla, poziom, wezel),
                   by = "id_wezla")
stopifnot(nrow(uzg2_miary) == nrow(uzg2_meta) * length(uzg2_rodziny) * length(uzg2_metody),
          all(is.finite(as.matrix(dplyr::select(uzg2_miary, MAE, RMSE, MASE, RMSSE)))))

# Średnie po 10 węzłach to miary opisowe; nie nazywamy ich błędem ogółem.
uzg2_podsumowanie <- uzg2_miary |>
  dplyr::group_by(rodzina, metoda) |>
  dplyr::summarise(
    MASE = mean(MASE), RMSSE = mean(RMSSE),
    `Średnie MAE` = mean(MAE), `Średnie RMSE` = mean(RMSE),
    .groups = "drop"
  )
uzg2_baza <- uzg2_podsumowanie |>
  dplyr::filter(metoda == "BASE") |>
  dplyr::select(rodzina, MASE_baza = MASE, RMSSE_baza = RMSSE)
uzg2_podsumowanie <- uzg2_podsumowanie |>
  dplyr::left_join(uzg2_baza, by = "rodzina") |>
  dplyr::mutate(
    `Zmiana MASE (%)` = 100 * (MASE / MASE_baza - 1),
    `Zmiana RMSSE (%)` = 100 * (RMSSE / RMSSE_baza - 1)
  )

# Zachowujemy osobno rzeczywiste miary dla każdego węzła.
uzg2_miary_wezel <- uzg2_miary |>
  dplyr::select(id_wezla, wezel, rodzina, metoda, MAE, RMSE, MASE, RMSSE)


# WLS-Struct pozostaje dostępny dla obliczeń rolling-origin.
metody_05 <- c("BASE", "BU", "TD-H", "TD-P", "MO-H", "MO-P",
               "OLS", "WLS-Var", "MinT-Sample", "MinT-Shrink")
miary_05 <- uzg2_miary |>
  filter(rodzina %in% modele_04, metoda %in% metody_05) |>
  rename(model = rodzina)

# Kontrolujemy zachowanie punktu startowego każdej metody oraz wspólną bazę.
prognozy_05 <- uzg2_prognozy |>
  filter(rodzina %in% modele_04, metoda %in% metody_05) |>
  rename(model = rodzina) |>
  left_join(select(prognozy_bazowe, id_wezla, model, data, bazowa = prognoza),
            by = c("id_wezla", "model", "data")) |>
  left_join(select(uzg2_meta, id_wezla, poziom), by = "id_wezla")
kotwice_05 <- prognozy_05 |>
  filter(metoda == "BASE" | (metoda == "BU" & poziom == "Kategorie") |
           (metoda %in% c("TD-H", "TD-P") & poziom == "Ogółem") |
           (metoda %in% c("MO-H", "MO-P") & poziom == "Grupy"))
stopifnot(nrow(prognozy_05) == nrow(prognozy_bazowe) * length(metody_05),
          all(is.finite(prognozy_05$bazowa)),
          all(abs(kotwice_05$prognoza - kotwice_05$bazowa) < 1e-8))

baza_05 <- bledy_bazowe |> select(id_wezla, model, MASE_baza = MASE)
zmiany_05 <- miary_05 |>
  left_join(baza_05, by = c("id_wezla", "model")) |>
  mutate(zmiana = MASE - MASE_baza)
stopifnot(all(is.finite(zmiany_05$zmiana)),
          all(abs(zmiany_05$zmiana[zmiany_05$metoda == "BASE"]) < 1e-10))

# Równość oceniamy na całej ścieżce prognozy w mld USD.
# Zbieżność MASE może też wystąpić przy różnych prognozach.
tolerancja_prognoz_05 <- 1e-8
tolerancja_mase_05 <- 1e-10
miesieczne_zmiany_05 <- prognozy_05 |>
  filter(metoda != "BASE") |>
  left_join(uzg2_walidacja, by = c("id_wezla", "data")) |>
  left_join(select(mianowniki_bazowe, id_wezla, mianownik_mase), by = "id_wezla") |>
  mutate(
    korekta = prognoza - bazowa,
    zmiana_bledu = (abs(prognoza - mld_usd) - abs(bazowa - mld_usd)) / mianownik_mase
  )

porownania_05 <- miesieczne_zmiany_05 |>
  group_by(metoda, model, id_wezla) |>
  summarise(
    liczba_miesiecy = n(),
    zmieniona_prognoza = any(abs(korekta) > tolerancja_prognoz_05),
    zmiana_z_miesiecy = mean(zmiana_bledu),
    .groups = "drop"
  ) |>
  inner_join(zmiany_05, by = c("metoda", "model", "id_wezla")) |>
  mutate(ocena = case_when(
    !zmieniona_prognoza ~ "Prognoza bez zmian",
    zmiana < -tolerancja_mase_05 ~ "Poprawa",
    zmiana > tolerancja_mase_05 ~ "Pogorszenie",
    TRUE ~ "Remis MASE"
  ))
stopifnot(
  nrow(porownania_05) == (length(metody_05) - 1L) * length(modele_04) * nrow(wezly),
  all(porownania_05$liczba_miesiecy == length(daty_walidacji)),
  all(is.finite(miesieczne_zmiany_05$zmiana_bledu)),
  all(abs(porownania_05$zmiana_z_miesiecy - porownania_05$zmiana) < tolerancja_mase_05),
  all(abs(porownania_05$zmiana[!porownania_05$zmieniona_prognoza]) < tolerancja_mase_05)
)

srednie_05 <- miary_05 |>
  group_by(model, metoda) |>
  group_modify(~ srednie_mase_hierarchii(.x)) |>
  ungroup() |>
  left_join(rename(srednie_bazowe, bazowa_wezly = MASE_wezly,
                   bazowa_poziomy = MASE_poziomy), by = "model") |>
  mutate(zmiana_wezly = MASE_wezly - bazowa_wezly,
         zmiana_poziomy = MASE_poziomy - bazowa_poziomy)
poziomy_05 <- miary_05 |>
  group_by(model, metoda, poziom) |>
  summarise(MASE = mean(MASE), .groups = "drop") |>
  left_join(
    bledy_bazowe |> group_by(model, poziom) |>
      summarise(MASE_baza = mean(MASE), .groups = "drop") |>
      mutate(poziom = as.character(poziom)),
    by = c("model", "poziom")
  ) |>
  mutate(zmiana = MASE - MASE_baza)

# ===== ORYGINALNY CHUNK: uzg2-funkcja-wykres (linia 5483) =====
# ============================================================
# wykres_uzgodnien() — wspólny styl ggplot dla metod uzgadniania
# ============================================================
#' Porównanie prognoz wybranych metod na jednym wykresie.
#' @param rodzina Model wejściowy, np. ETS_BC lub MIX.
#' @param metody Wektor nazw metod uzgadniania.
#' @param ids Identyfikatory węzłów, zgodne z uzg2_meta.
#' @return Obiekt ggplot; bez renderowania ani zapisu plików.
#' @details Każdy węzeł ma oś Y w mld USD, niezależną od innych węzłów.
#' @examples # wykres_uzgodnien("MIX", c("BASE", "BU"), uzg2_meta$id_wezla[1])
wykres_uzgodnien <- function(rodzina, metody, ids) {
  # --- 1. Walidacja -----------------------------------------
  stopifnot(length(rodzina) == 1L, rodzina %in% uzg2_rodziny,
            length(ids) > 0L, all(ids %in% uzg2_meta$id_wezla),
            length(metody) > 0L, all(metody %in% uzg2_metody))
  # --- 2. Dane do rysunku -----------------------------------
  d <- uzg2_prognozy |>
    dplyr::filter(.data$rodzina == .env$rodzina, metoda %in% metody,
                  id_wezla %in% ids) |>
    dplyr::left_join(dplyr::select(uzg2_meta, id_wezla, wezel), by = "id_wezla") |>
    dplyr::mutate(miesiac = as.Date(data),
                  wezel = factor(wezel, levels = uzg2_meta$wezel),
                  metoda = factor(metoda, levels = metody))
  rzeczywiste <- uzg2_walidacja |>
    dplyr::filter(id_wezla %in% ids) |>
    dplyr::left_join(dplyr::select(uzg2_meta, id_wezla, wezel), by = "id_wezla") |>
    dplyr::mutate(miesiac = as.Date(data),
                  wezel = factor(wezel, levels = uzg2_meta$wezel))
  # --- 3. Rysunek -------------------------------------------
  barwy <- c("BASE" = "#25374A", "BU" = "#007A60",
             "TD-H" = "#B35B00", "TD-P" = "#D97724",
             "MO-H" = "#0067A5", "MO-P" = "#85388F",
             "OLS" = "#0067A5", "WLS-Var" = "#B35B00",
             "MinT-Shrink" = "#8C2D19")
  typy <- c("BASE" = "solid", "BU" = "dashed", "TD-H" = "longdash",
            "TD-P" = "dotdash", "MO-H" = "dashed", "MO-P" = "longdash", "OLS" = "twodash", "WLS-Var" = "dotted",
            "MinT-Shrink" = "solid")
  ggplot2::ggplot(d, ggplot2::aes(x = miesiac, y = prognoza,
                                  colour = metoda, linetype = metoda)) +
    ggplot2::geom_line(linewidth = 0.85, alpha = 0.85) +
    ggplot2::geom_point(
      data = rzeczywiste,
      ggplot2::aes(x = miesiac, y = mld_usd), inherit.aes = FALSE,
      colour = wyglad$kolory$obserwacje, size = 1.35
    ) +
    ggplot2::facet_wrap(~wezel, scales = "free_y", ncol = min(2L, length(ids))) +
    ggplot2::scale_colour_manual(values = barwy, breaks = metody) +
    ggplot2::scale_linetype_manual(values = typy, breaks = metody) +
    ggplot2::scale_x_date(date_breaks = "3 months", date_labels = "%Y-%m") +
    ggplot2::labs(x = NULL, y = "mld USD", colour = "Metoda", linetype = "Metoda") +
    motyw_szeregow +
    ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 45, hjust = 1),
                   legend.position = wyglad$wykres$pozycja_legendy)
}
