# Ustawienia i funkcje prezentacji używane przez obliczenia oraz raport.
# `params` pochodzi z R/parametry.R; sekcje i runner wczytują go przed tym plikiem.
stopifnot(exists("params", inherits = TRUE))

library(dplyr)
library(ggplot2)
library(tibble)
library(tsibble)
library(fable)
library(fabletools)
library(knitr)
library(kableExtra)
library(stringr)

ustawienia_wygladu <- function() list(
  wykres = list(
    szerokosc = 7, wysokosc = 3.25, tekst = 10,
    zawijanie_etykiet = 32L, grubosc_linii = 0.75, pozycja_legendy = "bottom"
  ),
  kolory = list(
    tekst = "#213247", siatka = "#DEE6EE", panel = "#EDF3F8",
    obserwacje = "#25374A", walidacja = "#E6F0F8", granica = "#627A94",
    sezony = c("#C5D1DD", "#355A85"),
    modele = c(Naive = "#9A4D00", SNaive = "#007A60", ETS = "#0067A5",
               ARIMA = "#85388F", MIX = "#627A94"),
    zmiana = c(poprawa = "#21866B", zero = "#FFFFFF", pogorszenie = "#C55241"),
    boxcox = c(Obserwacje = "#25374A", `Bez BC` = "#8A96A3", `Z BC` = "#0067A5"),
    okresy = c(Trening = "#6B8EAD", Walidacja = "#D9AF70",
               `Test końcowy (niewykorzystywany)` = "#EDF3F8")
  ),
  linie_modeli = c(Naive = "dotted", SNaive = "longdash", ETS = "solid", ARIMA = "dotdash"),
  tabela = list(booktabs = TRUE, miejsca_dziesietne = 1L, przecinek = ",")
)
wyglad <- ustawienia_wygladu()
paleta <- c("#1B365D", "#D97724", "#2E6F40", "#8C2D19", "#4A7C9B",
            "#E5B25D", "#5C5346", "#6B8E23", "#8E6C8A", "#A3B18A")

knitr::opts_chunk$set(
  echo = FALSE, message = FALSE, warning = FALSE, fig.align = "center",
  fig.width = wyglad$wykres$szerokosc, fig.height = wyglad$wykres$wysokosc,
  out.width = "100%", fig.pos = "H", dev = "cairo_pdf", dev.args = list(family = "sans")
)
okres_sezonowy <- 12L
h_walidacji <- if (is.null(params$h_walidacji)) okres_sezonowy else params$h_walidacji
stopifnot(length(h_walidacji) == 1L, is.finite(h_walidacji),
          h_walidacji >= 1, h_walidacji == floor(h_walidacji))

miesiac <- function(x) format(x, "%Y-%m")

# Wybieramy czytelniejszy napis na podstawie rzeczywistej barwy pola mapy.
kolor_etykiety <- function(tlo) {
  luminancja <- function(kolory) {
    rgb <- t(grDevices::col2rgb(kolory)) / 255
    rgb <- ifelse(rgb <= 0.04045, rgb / 12.92, ((rgb + 0.055) / 1.055)^2.4)
    as.vector(rgb %*% c(0.2126, 0.7152, 0.0722))
  }
  jasnosc <- luminancja(tlo)
  ciemny <- luminancja(wyglad$kolory$tekst)
  kontrast_ciemny <- (pmax(jasnosc, ciemny) + 0.05) / (pmin(jasnosc, ciemny) + 0.05)
  ifelse(1.05 / (jasnosc + 0.05) > kontrast_ciemny, "#FFFFFF", wyglad$kolory$tekst)
}

liczba <- function(x, digits = wyglad$tabela$miejsca_dziesietne) {
  formatC(x, format = "f", digits = digits,
          decimal.mark = wyglad$tabela$przecinek, big.mark = " ")
}

# Tabela tekstowa, np. zestawienie dwóch średnich MASE w jednej komórce.
tabela_raportu <- function(x, podpis, ...) {
  tab <- knitr::kable(x, caption = podpis, booktabs = wyglad$tabela$booktabs, ...)
  if (knitr::is_latex_output() && !isTRUE(list(...)$longtable)) {
    tab <- kableExtra::kable_styling(tab, latex_options = "HOLD_position")
  }
  tab
}

# Tabele wyników: porównujemy liczby przed zaokrągleniem i pogrubiamy także remisy.
# `kolumny_oceny` wskazuje nazwy lub numery porównywanych kolumn liczbowych.
tabela_praca <- function(dane, podpis, nazwy_kolumn = names(dane),
                         zrodlo = "Opracowanie własne.", miejsca_dz = 2,
                         rozmiar_czcionki = 10, wyroznienie = "brak",
                         kryterium = "min", kolumny_oceny = NULL) {
  stopifnot(is.data.frame(dane), nrow(dane) > 0L, ncol(dane) > 0L,
            length(nazwy_kolumn) == ncol(dane))
  wyroznienie <- match.arg(wyroznienie, c("brak", "kolumny", "wiersze"))
  kryterium <- match.arg(kryterium, c("min", "max"))
  format_wyjscia <- if (knitr::is_latex_output()) "latex" else "html"
  indeksy <- if (is.null(kolumny_oceny)) {
    which(vapply(dane, is.numeric, logical(1)))
  } else if (is.character(kolumny_oceny)) {
    match(kolumny_oceny, names(dane))
  } else kolumny_oceny

  pogrub <- matrix(FALSE, nrow(dane), ncol(dane))
  if (wyroznienie != "brak") {
    stopifnot(length(indeksy) > 0L, !anyNA(indeksy),
              all(vapply(dane[indeksy], is.numeric, logical(1))),
              all(is.finite(as.matrix(dane[indeksy]))))
    ekstremum <- if (kryterium == "min") min else max
    if (wyroznienie == "kolumny") {
      for (j in indeksy) pogrub[, j] <- dane[[j]] == ekstremum(dane[[j]])
    } else {
      for (i in seq_len(nrow(dane))) {
        wartosci <- vapply(indeksy, function(j) as.numeric(dane[[j]][i]), numeric(1))
        pogrub[i, indeksy] <- wartosci == ekstremum(wartosci)
      }
    }
  }

  tab <- kableExtra::kbl(
    dane, format = format_wyjscia, booktabs = TRUE, row.names = FALSE,
    caption = podpis, col.names = nazwy_kolumn,
    align = ifelse(vapply(dane, is.numeric, logical(1)), "r", "l"),
    digits = rep(miejsca_dz, length.out = ncol(dane)),
    format.args = list(decimal.mark = ",", big.mark = " "), escape = TRUE
  )
  tab <- kableExtra::kable_styling(tab, latex_options = "HOLD_position",
    full_width = FALSE, font_size = rozmiar_czcionki, position = "center")
  tab <- kableExtra::row_spec(tab, 0, bold = TRUE, color = "#1B365D", background = "#EEF2F6")
  for (j in indeksy) {
    if (any(pogrub[, j])) tab <- kableExtra::column_spec(tab, j, bold = pogrub[, j])
  }
  if (!is.null(zrodlo) && nzchar(zrodlo)) {
    tab <- kableExtra::footnote(tab, general = zrodlo, general_title = "Źródło: ",
      footnote_as_chunk = TRUE, threeparttable = (format_wyjscia == "latex"),
      fixed_small_size = TRUE, title_format = "italic")
  }
  tab
}

# Podpisy nie mogą przekazywać surowych znaków %, _ czy & do LaTeX/HTML.
tekst_latex <- function(x) {
  slownik <- c("\\" = "\\textbackslash{}", "{" = "\\{", "}" = "\\}",
    "#" = "\\#", "$" = "\\$", "%" = "\\%", "&" = "\\&", "_" = "\\_",
    "~" = "\\textasciitilde{}", "^" = "\\textasciicircum{}")
  znaki <- strsplit(x, "", fixed = TRUE)[[1L]]
  zamiany <- unname(slownik[znaki])
  znaki[!is.na(zamiany)] <- zamiany[!is.na(zamiany)]
  paste0(znaki, collapse = "")
}
tekst_html <- function(x) {
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  x <- gsub(">", "&gt;", x, fixed = TRUE)
  gsub('"', "&quot;", x, fixed = TRUE)
}

# Zapis i numeracja wykresów. Poza Knit funkcja zwraca obiekt(y) ggplot.
renderuj_rysunki_pracy <- function(wykresy, podpis, zrodlo = "Opracowanie własne.",
                                  szerokosc = 7, wysokosc = 4.8, zatrzymaj_pozycje = TRUE) {
  stopifnot(length(wykresy) > 0L, all(vapply(wykresy, inherits, logical(1), "ggplot")))
  pdf <- knitr::is_latex_output()
  if (!pdf && !knitr::is_html_output()) {
    return(if (length(wykresy) == 1L) wykresy[[1L]] else wykresy)
  }
  etykieta <- gsub("[^A-Za-z0-9_-]", "-", knitr::opts_current$get("label"))
  fragmenty <- character(length(wykresy))
  for (i in seq_along(wykresy)) {
    podpis_i <- if (length(wykresy) == 1L) podpis else
      sprintf("%s (część %d z %d)", podpis, i, length(wykresy))
    sciezka <- knitr::fig_path(if (pdf) "pdf" else "png", number = i)
    dir.create(dirname(sciezka), recursive = TRUE, showWarnings = FALSE)
    ggplot2::ggsave(sciezka, wykresy[[i]],
      device = if (pdf) grDevices::cairo_pdf else "png",
      width = szerokosc, height = wysokosc, units = "in", bg = "white", dpi = 180)
    id <- paste0(etykieta, "-", i)
    pokaz_zrodlo <- !is.null(zrodlo) && nzchar(zrodlo)
    if (pdf) {
      zrodlo_tekst <- if (pokaz_zrodlo) paste0(
        "{\\footnotesize\\itshape Źródło: ", tekst_latex(zrodlo), "\\par}\n") else ""
      fragmenty[i] <- paste0(
        "\n\\begin{figure}[", if (zatrzymaj_pozycje) "H" else "htbp", "]\n",
        "\\centering\n\\includegraphics[width=0.98\\linewidth,",
        "height=0.75\\textheight,keepaspectratio]{", chartr("\\", "/", sciezka), "}\n",
        "\\caption{", tekst_latex(podpis_i), "}\n\\label{fig:", id, "}\n",
        zrodlo_tekst, "\\end{figure}\n")
    } else {
      zrodlo_tekst <- if (pokaz_zrodlo) paste0(
        "<div><small><em>Źródło: ", tekst_html(zrodlo), "</em></small></div>") else ""
      fragmenty[i] <- paste0('\n<figure id="fig-', id, '" style="text-align:center;">\n',
        '<img src="', tekst_html(sciezka), '" alt="', tekst_html(podpis_i),
        '" style="max-width:98%;height:auto;">\n<figcaption>', tekst_html(podpis_i),
        zrodlo_tekst, "</figcaption>\n</figure>\n")
    }
  }
  knitr::asis_output(paste(fragmenty, collapse = "\n\n"))
}

# Pierścień udziałów kategorii. Geometria i rozmieszczenie małych etykiet
# pozostają takie jak w dotychczasowym raporcie; nie używamy coord_polar().
wykres_kolowy <- function(dane, podpis, zrodlo = "Opracowanie własne.",
                          kolory = paleta, prog_etykiety = 0.05,
                          szerokosc = 7, wysokosc = 4.8, zawijanie_legendy = 28) {
  stopifnot(all(is.finite(dane$lacznie)), all(dane$lacznie >= 0), sum(dane$lacznie) > 0)
  pozycje <- data.frame(kategoria = as.character(dane$kategoria), wartosc = dane$lacznie) |>
    dplyr::group_by(kategoria) |>
    dplyr::summarise(wartosc = sum(wartosc), .groups = "drop") |>
    dplyr::arrange(dplyr::desc(wartosc))
  pozycje$udzial <- pozycje$wartosc / sum(pozycje$wartosc)
  pozycje$procent <- paste0(formatC(100 * pozycje$udzial,
    format = "f", digits = 1, decimal.mark = ","), "%")
  nazwy <- pozycje$kategoria
  pozycje$kategoria <- factor(pozycje$kategoria, levels = nazwy)
  paleta_wykresu <- stats::setNames(unname(kolory[seq_along(nazwy)]), nazwy)
  pozycje$koniec <- 1 - cumsum(pozycje$udzial) + pozycje$udzial
  pozycje$poczatek <- pozycje$koniec - pozycje$udzial
  pozycje$kat_poczatek <- 2 * pi * pozycje$poczatek
  pozycje$kat_koniec <- 2 * pi * pozycje$koniec
  pozycje$kat_srodek <- (pozycje$kat_poczatek + pozycje$kat_koniec) / 2
  segmenty <- lapply(seq_len(nrow(pozycje)), function(i) {
    katy <- seq(pozycje$kat_poczatek[i], pozycje$kat_koniec[i], length.out = 181L)
    data.frame(kategoria = pozycje$kategoria[i],
      x = c(sin(katy), 0.5 * sin(rev(katy))),
      y = c(cos(katy), 0.5 * cos(rev(katy))))
  })
  segmenty <- do.call(rbind, segmenty)
  pozycje$x_wewn <- 0.75 * sin(pozycje$kat_srodek)
  pozycje$y_wewn <- 0.75 * cos(pozycje$kat_srodek)
  duze <- dplyr::filter(pozycje, udzial >= prog_etykiety, udzial > 0)
  male <- dplyr::filter(pozycje, udzial < prog_etykiety, udzial > 0) |>
    dplyr::mutate(
      strona = ifelse(sin(kat_srodek) >= 0, "prawa", "lewa"),
      x_start = 1.01 * sin(kat_srodek), y_start = 1.01 * cos(kat_srodek),
      x_zalamanie = 1.12 * sin(kat_srodek), y_zalamanie = 1.12 * cos(kat_srodek),
      x_koniec = ifelse(strona == "prawa", 1.19, -1.19),
      x_napis = ifelse(strona == "prawa", 1.24, -1.24),
      hjust_napis = ifelse(strona == "prawa", 0, 1), y_napis = y_start * 1.14)

  # Etykiety rozsuwamy osobno po obu stronach, zachowując kolejność wycinków.
  for (bok in c("prawa", "lewa")) {
    idx <- which(male$strona == bok)
    if (!length(idx)) next
    idx <- idx[order(male$y_start[idx], decreasing = TRUE)]
    odstep <- min(0.1, 2.4 / max(1, length(idx) - 1L))
    pozycje_y <- pmax(-1.2, pmin(1.2, male$y_napis[idx]))
    if (length(idx) > 1L) {
      for (j in 2:length(idx)) pozycje_y[j] <- min(pozycje_y[j], pozycje_y[j - 1L] - odstep)
    }
    if (min(pozycje_y) < -1.2) pozycje_y <- pozycje_y + (-1.2 - min(pozycje_y))
    if (max(pozycje_y) > 1.2) pozycje_y <- pozycje_y - (max(pozycje_y) - 1.2)
    male$y_napis[idx] <- pozycje_y
  }

  p <- ggplot2::ggplot(segmenty, ggplot2::aes(x, y, group = kategoria, fill = kategoria)) +
    ggplot2::geom_polygon(colour = "white", linewidth = 0.8) +
    ggplot2::coord_fixed(xlim = c(-1.67, 1.67), ylim = c(-1.32, 1.32),
                        expand = FALSE, clip = "off") +
    ggplot2::scale_fill_manual(values = paleta_wykresu, breaks = nazwy,
      labels = stringr::str_wrap(nazwy, width = zawijanie_legendy), drop = FALSE) +
    ggplot2::labs(fill = "Kategoria") + ggplot2::theme_void(base_size = 11) +
    ggplot2::theme(text = ggplot2::element_text(colour = "#1B365D"),
      legend.position = "right",
      legend.title = ggplot2::element_text(size = 11, face = "bold", colour = "#1B365D"),
      legend.text = ggplot2::element_text(size = 11 * 0.92, colour = "#1B365D", lineheight = 1),
      legend.key.width = grid::unit(0.5, "cm"), legend.key.height = grid::unit(0.52, "cm"),
      legend.spacing.y = grid::unit(0.08, "cm"), plot.margin = ggplot2::margin(5, 8, 5, 8)) +
    ggplot2::geom_text(data = duze, ggplot2::aes(x_wewn, y_wewn, label = procent),
      inherit.aes = FALSE, colour = "white", fontface = "bold", size = 3.5, show.legend = FALSE) +
    ggplot2::geom_segment(data = male, ggplot2::aes(x_start, y_start,
      xend = x_zalamanie, yend = y_zalamanie), inherit.aes = FALSE, colour = "#627A94", linewidth = 0.3) +
    ggplot2::geom_segment(data = male, ggplot2::aes(x_zalamanie, y_zalamanie,
      xend = x_koniec, yend = y_napis), inherit.aes = FALSE, colour = "#627A94", linewidth = 0.4) +
    ggplot2::geom_text(data = male, ggplot2::aes(x_napis, y_napis, label = procent, hjust = hjust_napis),
      inherit.aes = FALSE, colour = "#1B365D", fontface = "bold", size = 3.5, show.legend = FALSE)

  # Zachowujemy dotychczasowy identyfikator rysunku, używany przez odsyłacz w EDA.
  pdf <- knitr::is_latex_output()
  if (!pdf && !knitr::is_html_output()) return(p)
  sciezka <- knitr::fig_path(if (pdf) "pdf" else "png", number = 1L)
  dir.create(dirname(sciezka), recursive = TRUE, showWarnings = FALSE)
  ggplot2::ggsave(sciezka, p, device = if (pdf) grDevices::cairo_pdf else "png",
    width = szerokosc, height = wysokosc, units = "in", bg = "white", dpi = 180)
  id <- gsub("[^A-Za-z0-9_-]", "-", knitr::opts_current$get("label"))
  if (pdf) {
    wynik <- paste0("\n\\begin{figure}[H]\n\\centering\n",
      "\\includegraphics[width=0.99\\linewidth]{", chartr("\\", "/", sciezka), "}\n",
      "\\caption{", tekst_latex(podpis), "}\n\\label{fig:", id, "}\n",
      "{\\footnotesize\\itshape Źródło: ", tekst_latex(zrodlo), "\\par}\n\\end{figure}\n")
  } else {
    wynik <- paste0('\n<figure id="fig-', id, '" style="text-align:center;">\n',
      '<img src="', tekst_html(sciezka), '" alt="', tekst_html(podpis),
      '" style="max-width:99%;height:auto;">\n<figcaption>', tekst_html(podpis),
      "<div><small><em>Źródło: ", tekst_html(zrodlo), "</em></small></div></figcaption>\n</figure>\n")
  }
  knitr::asis_output(paste0("\n", wynik, "\n"))
}

# Obie funkcje EDA zwracają pojedynczy wykres; parę osadza fragment 02_eda.Rmd.
wykres_szeregow <- function(dane, id_wezlow, data_walidacji, rozmiar_czcionki = 9) {
  wybrane <- dplyr::filter(dane, id_wezla %in% id_wezlow)
  stopifnot(nrow(wybrane) > 0L, inherits(wybrane$miesiac, "Date"))
  ggplot2::ggplot(wybrane, ggplot2::aes(miesiac, mld_usd)) +
    ggplot2::annotate("rect", xmin = data_walidacji, xmax = max(wybrane$miesiac) + 16,
      ymin = -Inf, ymax = Inf, fill = wyglad$kolory$walidacja) +
    ggplot2::geom_vline(xintercept = data_walidacji, colour = wyglad$kolory$granica,
      linetype = "dashed", linewidth = 0.35) +
    ggplot2::geom_line(colour = wyglad$kolory$obserwacje, linewidth = wyglad$wykres$grubosc_linii) +
    ggplot2::facet_wrap(ggplot2::vars(panel), scales = "fixed", ncol = 1L,
      labeller = ggplot2::labeller(panel = ggplot2::label_wrap_gen(width = wyglad$wykres$zawijanie_etykiet))) +
    ggplot2::scale_x_date(date_labels = "%Y", breaks = scales::breaks_pretty(n = 4)) +
    ggplot2::scale_y_continuous(labels = scales::label_number(decimal.mark = ",", big.mark = " ")) +
    ggplot2::labs(x = NULL, y = "mld USD") + motyw_szeregow +
    ggplot2::theme(text = ggplot2::element_text(size = rozmiar_czcionki, colour = wyglad$kolory$tekst),
      legend.position = "none")
}

wykres_sezonowosci <- function(dane, id_wezlow, rozmiar_czcionki = 9) {
  wybrane <- dplyr::filter(dane, id_wezla %in% id_wezlow)
  stopifnot(nrow(wybrane) > 0L)
  najnowszy_rok <- max(wybrane$rok)
  zakres_lat <- range(wybrane$rok)
  ggplot2::ggplot(wybrane, ggplot2::aes(nr_miesiaca, mld_usd, group = rok, colour = rok)) +
    ggplot2::geom_line(data = dplyr::filter(wybrane, rok != najnowszy_rok),
      linewidth = wyglad$wykres$grubosc_linii, alpha = 0.65) +
    ggplot2::geom_line(data = dplyr::filter(wybrane, rok == najnowszy_rok),
      linewidth = wyglad$wykres$grubosc_linii * 1.8, alpha = 1) +
    ggplot2::facet_wrap(ggplot2::vars(panel), scales = "fixed", ncol = 1L,
      labeller = ggplot2::labeller(panel = ggplot2::label_wrap_gen(width = wyglad$wykres$zawijanie_etykiet))) +
    ggplot2::scale_x_continuous(breaks = 1:12,
      labels = c("sty", "lut", "mar", "kwi", "maj", "cze", "lip", "sie", "wrz", "paź", "lis", "gru")) +
    ggplot2::scale_y_continuous(labels = scales::label_number(decimal.mark = ",", big.mark = " ")) +
    ggplot2::scale_colour_gradientn(colours = wyglad$kolory$sezony, limits = zakres_lat,
      breaks = sort(unique(zakres_lat)), labels = scales::label_number(accuracy = 1, big.mark = "")) +
    ggplot2::labs(x = NULL, y = "mld USD", colour = "Rok") + motyw_szeregow +
    ggplot2::theme(text = ggplot2::element_text(size = rozmiar_czcionki, colour = wyglad$kolory$tekst),
      legend.position = "bottom")
}
