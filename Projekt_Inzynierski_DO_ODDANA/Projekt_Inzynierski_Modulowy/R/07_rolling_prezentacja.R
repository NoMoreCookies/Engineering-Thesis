# Wyłącznie prezentacja i agregacja zapisanych błędów; bez estymacji modeli.
rolling_metody_raportu <- c("BASE", "BU", "TD-H", "TD-P", "MO-H", "MO-P",
                           "OLS", "WLS-Var", "WLS-Struct", "MinT-Sample", "MinT-Shrink")
rolling_nazwa <- function(x) ifelse(x == "SNaive", "Seasonal Naive", x)

# Zmiana ujemna oznacza poprawę. BASE musi występować raz na grupę.
rolling_zmiany <- function(dane, klucze) {
  baza <- dane |>
    dplyr::filter(metoda == "BASE") |>
    dplyr::select(dplyr::all_of(klucze), MASE_BASE = MASE, RMSSE_BASE = RMSSE)
  stopifnot(!anyDuplicated(baza[klucze]), all(baza$MASE_BASE > 0),
            all(baza$RMSSE_BASE > 0))
  wynik <- dane |>
    dplyr::left_join(baza, by = klucze) |>
    dplyr::mutate(zmiana_MASE = 100 * (MASE / MASE_BASE - 1),
                  zmiana_RMSSE = 100 * (RMSSE / RMSSE_BASE - 1))
  stopifnot(!anyNA(wynik), all(is.finite(wynik$zmiana_MASE)),
            all(is.finite(wynik$zmiana_RMSSE)))
  wynik
}

# RMSSE najpierw liczymy w węźle, potem uśredniamy po węzłach,
# zgodnie z kontraktem rolling_podsumowanie (nie średnia RMSSE okien).
rolling_agreguj_bledy <- function(bledy, horyzonty, grupy = character()) {
  dplyr::bind_rows(lapply(horyzonty, function(H) {
    bledy |>
      dplyr::filter(krok <= H) |>
      dplyr::group_by(dplyr::across(dplyr::all_of(c(grupy, "id_wezla", "rodzina", "metoda")))) |>
      dplyr::summarise(MASE = mean(blad_skalowany),
                       RMSSE = sqrt(mean(blad_kwadrat_skalowany)), .groups = "drop") |>
      dplyr::group_by(dplyr::across(dplyr::all_of(c(grupy, "rodzina", "metoda")))) |>
      dplyr::summarise(MASE = mean(MASE), RMSSE = mean(RMSSE), .groups = "drop") |>
      dplyr::mutate(horyzont = H)
  }))
}

rolling_lider <- function(dane, grupy, miara = "MASE") {
  dane |>
    dplyr::group_by(dplyr::across(dplyr::all_of(grupy))) |>
    dplyr::arrange(.data[[miara]], match(metoda, rolling_metody_raportu), .by_group = TRUE) |>
    dplyr::slice_head(n = 1L) |>
    dplyr::ungroup()
}

rolling_kolory_metod <- function() c(
  BASE = wyglad$kolory$obserwacje, BU = wyglad$kolory$modele[["SNaive"]],
  `TD-H` = "#B35B00", `TD-P` = "#D97724", `MO-H` = "#0067A5", `MO-P` = "#85388F",
  OLS = wyglad$kolory$modele[["ETS"]], `WLS-Var` = wyglad$kolory$acf_roczne,
  `WLS-Struct` = wyglad$kolory$modele[["Naive"]],
  `MinT-Sample` = "#56733B",
  `MinT-Shrink` = wyglad$kolory$modele[["ARIMA"]]
)

rolling_tabela_uzgodnien <- function(dane, rodzina) {
  d <- dplyr::filter(dane, .data$rodzina == .env$rodzina)
  if (!nrow(d)) return(invisible(NULL))
  tab <- d |>
    dplyr::arrange(match(metoda, rolling_metody_raportu)) |>
    dplyr::transmute(Metoda = metoda, MASE, RMSSE,
      `Zmiana MASE (%)` = zmiana_MASE, `Zmiana RMSSE (%)` = zmiana_RMSSE)
  print(tabela_praca(tab, podpis = paste0(rodzina, ": skuteczność uzgadniania, H = 12"),
    miejsca_dz = c(0, 3, 3, 2, 2), wyroznienie = "kolumny", kolumny_oceny = 2:5,
    rozmiar_czcionki = 9))
  invisible(NULL)
}

rolling_schemat <- function(ustawienia, punkty, daty_uczenia, daty_testu) {
  stopifnot(identical(as.integer(punkty), seq.int(ustawienia$minimum_trening,
    length(daty_uczenia) - ustawienia$maksimum_horyzontu, ustawienia$krok_poczatku)),
    max(daty_uczenia) < min(daty_testu))
  n <- length(punkty)
  pokaz <- unique(c(head(seq_len(n), 3L), tail(seq_len(n), 3L)))
  pozycje <- match(pokaz, pokaz)
  luka <- n > length(pokaz)
  if (luka) pozycje[pokaz > 3L] <- pozycje[pokaz > 3L] + 1L
  daty <- as.Date(c(daty_uczenia, daty_testu))
  # Końce przedziałów to początki kolejnych miesięcy.
  granice <- c(daty, seq(tail(daty, 1), by = "month", length.out = 2L)[2L])
  okna <- tibble::tibble(iteracja = pokaz, y = pozycje, n = punkty[pokaz])
  paski <- dplyr::bind_rows(
    dplyr::transmute(okna, y, od = granice[1L], do = granice[n + 1L], typ = "Trening"),
    dplyr::transmute(okna, y, od = granice[n + 1L],
                     do = granice[n + ustawienia$maksimum_horyzontu + 1L], typ = "Walidacja")
  )
  koniec <- length(daty_uczenia)
  g <- ggplot2::ggplot() +
    ggplot2::geom_rect(data = tibble::tibble(od = granice[koniec + 1L], do = tail(granice, 1),
      dol = 0.4, gora = max(pozycje) + 0.6),
      ggplot2::aes(xmin = od, xmax = do, ymin = dol, ymax = gora,
                   fill = "Test końcowy (niewykorzystywany)")) +
    ggplot2::geom_rect(data = paski, ggplot2::aes(xmin = od, xmax = do,
      ymin = y - 0.31, ymax = y + 0.31, fill = typ)) +
    ggplot2::geom_vline(xintercept = granice[koniec + 1L],
                        colour = wyglad$kolory$granica, linetype = "dashed") +
    ggplot2::annotate("text", x = granice[koniec + 1L] +
      (tail(granice, 1) - granice[koniec + 1L]) / 2,
      y = mean(range(pozycje)), label = "Test\nkońcowy\npoza RO", size = 3,
      colour = wyglad$kolory$tekst) +
    ggplot2::scale_fill_manual(values = c(Trening = wyglad$kolory$modele[["ETS"]],
      Walidacja = wyglad$kolory$modele[["SNaive"]],
      `Test końcowy (niewykorzystywany)` = wyglad$kolory$panel),
      breaks = c("Trening", "Walidacja", "Test końcowy (niewykorzystywany)")) +
    ggplot2::scale_x_date(date_breaks = "2 years", date_labels = "%Y",
                          limits = range(granice), expand = ggplot2::expansion(mult = 0.01)) +
    ggplot2::scale_y_reverse(breaks = pozycje,
      labels = paste0(pokaz, " (", punkty[pokaz], " mies.)")) +
    ggplot2::labs(x = "Czas (miesiące)", y = "Iteracja (długość treningu)", fill = NULL) +
    motyw_szeregow + ggplot2::theme(legend.position = "bottom", legend.text = ggplot2::element_text(size = 8),
                                   panel.grid.minor = ggplot2::element_blank())
  if (luka) g <- g + ggplot2::annotate("text", x = granice[ustawienia$minimum_trening],
                                      y = 4, label = "...", size = 5)
  g
}

rolling_wykres_horyzontu <- function(dane, wartosci, rodziny, etykieta,
                                    metody = rolling_metody_raportu) {
  dlugie <- dane |>
    dplyr::filter(rodzina %in% rodziny, metoda %in% metody) |>
    dplyr::mutate(metoda = factor(metoda, levels = metody), rodzina = factor(rodzina, levels = rodziny)) |>
    tidyr::pivot_longer(dplyr::all_of(wartosci), names_to = "miara", values_to = "wartosc") |>
    dplyr::mutate(miara = sub("zmiana_", "", miara))
  g <- ggplot2::ggplot(dlugie, ggplot2::aes(horyzont, wartosc, colour = metoda,
                                          linetype = metoda, group = metoda)) +
    ggplot2::geom_line(linewidth = 0.65) + ggplot2::geom_point(size = 1.5) +
    ggplot2::facet_grid(miara ~ rodzina, scales = "free_y") +
    ggplot2::scale_x_continuous(breaks = sort(unique(dane$horyzont))) +
    ggplot2::scale_colour_manual(values = rolling_kolory_metod()) +
    ggplot2::scale_linetype_manual(values = c(BASE = "solid", BU = "dashed",
      `TD-H` = "longdash", `TD-P` = "dotdash", `MO-H` = "dashed", `MO-P` = "longdash",
      OLS = "twodash", `WLS-Var` = "dotted", `WLS-Struct` = "dotdash",
      `MinT-Sample` = "longdash", `MinT-Shrink` = "solid")) +
    ggplot2::labs(x = "Horyzont H (miesiące)", y = etykieta, colour = NULL, linetype = NULL) +
    motyw_szeregow + ggplot2::theme(legend.position = "bottom", legend.text = ggplot2::element_text(size = 8)) +
    ggplot2::guides(colour = ggplot2::guide_legend(nrow = 3),
                    linetype = ggplot2::guide_legend(nrow = 3))
  if (any(grepl("zmiana", wartosci))) g <- g +
    ggplot2::geom_hline(yintercept = 0, colour = wyglad$kolory$granica, linewidth = 0.3)
  g
}
