# Wspólne definicje wyciągnięte z pełnego R Markdown, bez zmiany ich treści.
# UWAGA: funkcje i ustawienia są ładowane przy obliczeniach i renderowaniu.
# Parametry `params` są ustawiane WYŁĄCZNIE przed uruchomieniem tego pliku:
# - podczas Knit: przez YAML bieżącego dokumentu R Markdown (zablokowane wiązanie),
# - podczas obliczeń: przez e$params w R/01_cache.R z R/parametry.R.
# Nie przypisuj tutaj wartości do `params`, również warunkowo.
if (!exists("params", inherits = TRUE)) {
  stop("Nie znaleziono 'params'. Uruchom sekcję przez Knit lub Rscript uruchom.R; konfiguracja obliczeń jest w R/parametry.R.")
}

# ===== ORYGINALNY CHUNK: konfiguracja-wygladu (linia 30) =====
# KONFIGURACJA STYLU | wejście: ustawienia YAML; wynik: lista `wyglad`.
# Zmiany barw, rozmiarów i parametrów prezentacji wprowadzamy w jednym miejscu.
# Ten chunk nie tworzy wykresów ani tabel; przechowuje tylko ich ustawienia.

# Ustawienia strony są w YAML (geometry, fontsize). Tu ustawiamy wykresy i tabele.
wyglad <- list(
  wykres = list(
    szerokosc = 7, wysokosc = 3.25, tekst = 10,
    kolumny = 2L, wiersze = 2L, zawijanie_etykiet = 32L,
    punkty_prognoz = 0.75, grubosc_linii = 0.75, pozycja_legendy = "bottom"
  ),
  kolory = list(
    tekst = "#213247", siatka = "#DEE6EE", panel = "#EDF3F8",
    obserwacje = "#25374A", walidacja = "#E6F0F8", granica = "#627A94",
    acf = "#7C8FA5", acf_roczne = "#007A77",
    sezony = c("#C5D1DD", "#355A85"),
    modele = c(Naive = "#9A4D00", SNaive = "#007A60", ETS = "#0067A5", ARIMA = "#85388F")
  ),
  linie_modeli = c(Naive = "dotted", SNaive = "longdash", ETS = "solid", ARIMA = "dotdash"),
  tabela = list(booktabs = TRUE, miejsca_dziesietne = 1L, przecinek = ","),
  historia_prognoz = 12L,
  cykle_acf = 3L,
  wysokosc_porownania_acf = 4.8,
  kategorie_do_omowienia = c("Podatki od przedsiębiorstw", "Cła")
)

# ===== ORYGINALNY CHUNK: setup (linia 58) =====
# PARAMETRY I FUNKCJE POMOCNICZE | wynik: opcje knitr, horyzont walidacji,
# formatowanie dat/liczb i funkcja tabel, używana później w raporcie.
# Nie wyświetlamy wyników: są potrzebne we wszystkich kolejnych częściach.

knitr::opts_chunk$set(
  echo = FALSE, message = FALSE, warning = FALSE, fig.align = "center",
  fig.width = wyglad$wykres$szerokosc, fig.height = wyglad$wykres$wysokosc,
  out.width = "100%", fig.pos = "H",
  dev = "cairo_pdf", dev.args = list(family = "sans")
)

okres_sezonowy <- 12L # Roczny cykl obserwacji miesięcznych.
h_walidacji <- params$h_walidacji
if (is.null(h_walidacji)) h_walidacji <- okres_sezonowy

dodatnia_liczba_calkowita <- function(x) {
  is.numeric(x) && length(x) == 1L && is.finite(x) && x >= 1 && x == floor(x)
}
stopifnot(
  "Horyzont walidacji musi być dodatnią liczbą całkowitą." =
    dodatnia_liczba_calkowita(h_walidacji)
)

miesiac <- function(x) format(x, "%Y-%m")
liczba <- function(x, digits = wyglad$tabela$miejsca_dziesietne) {
  formatC(x, format = "f", digits = digits,
          decimal.mark = wyglad$tabela$przecinek, big.mark = " ")
}
tabela_raportu <- function(x, podpis, ...) {
  # Klasyczna tabela raportowa: pozostawiamy dotychczasową strukturę kable.
  tab <- knitr::kable(x, caption = podpis, booktabs = wyglad$tabela$booktabs, ...)
  # Zwykła tabela z podpisem staje się w LaTeX obiektem pływającym.
  # HOLD_position stosuje [H], a więc blokuje jej wędrówkę na górę strony.
  # longtable jest środowiskiem NIEpływającym: pomijamy opcję [H].
  if (knitr::is_latex_output() && !isTRUE(list(...)$longtable)) {
    tab <- kableExtra::kable_styling(tab, latex_options = "HOLD_position")
  }
  tab
}

# ===== ORYGINALNY CHUNK: paleta-kolorow (linia 100) =====
# DEFINICJE BARW | palety wykresów i schematu hierarchii.
# Nie powstaje tu wykres: wektory kolorów są wykorzystywane później.

paleta_finansowa <- c(
  "Rzeczywiste"      = "#1B365D", # Głęboki granat (Oxford Navy)
  "Predykcja"        = "#D97724", # Ciepły bursztyn / Ochra
  "Benchmark"        = "#6E7781", # Grafitowy szary
  "Model_Dodatkowy"  = "#2E6F40", # Stonowana zieleń leśna (opcjonalnie)
  "Siatka_Tla"       = "#E5E7EB"  # Jasny popiel
)


paleta <- c(
  "#1B365D", # 1. Głęboki granat (Oxford Navy)
  "#D97724", # 2. Ciepły bursztyn
  "#2E6F40", # 3. Leśna zieleń
  "#8C2D19", # 4. Ciemny terakotowy / rdzawy
  "#4A7C9B", # 5. Stalowy błękit
  "#E5B25D", # 6. Stonowane złoto / musztarda
  "#5C5346", # 7. Ciepły grafit / taupe
  "#6B8E23", # 8. Oliwkowy
  "#8E6C8A", # 9. Przygaszona śliwka
  "#A3B18A"  # 10. Szałwiowy
)

# ===== ORYGINALNY CHUNK: biblioteki (linia 127) =====
# PAKIETY | wczytujemy narzędzia do przekształceń, szeregów, modeli,
# wizualizacji, formatowania raportu i tabel.
# Wszystkie poniższe chunki zakładają, że pakiety zostały załadowane.

library(dplyr)
library(ggplot2)

library(tibble)
library(tsibble)

library(fable)
library(fabletools)

library(knitr)
library(kableExtra)

library(stringr)

# ===== ORYGINALNY CHUNK: funkcja-tabela-praca (linia 626) =====
# DEFINICJA FUNKCJI TABEL | bez renderowania przykładowych tabel.
# Wszystkie tryby min/max, formatowania liczb i źródeł pozostają bez zmian.
# Jedyna zmiana zachowania: dla PDF domyślnie używamy [H] zamiast pływania.

# ============================================================
# tabela_praca() — spójne tabele do pracy inżynierskiej
# Wymagane pakiety: knitr, kableExtra
# Obsługiwane formaty: PDF (LaTeX) i HTML
# Dokumentacja: DOKUMENTACJA_tabela_praca.md
# ============================================================

#' Tabela wyników do raportu naukowego (HTML / PDF)
#'
#' @param dane Ramka danych (data.frame lub tibble), co najmniej 1 wiersz i 1 kolumna.
#' @param podpis Podpis wyświetlany nad tabelą.
#' @param nazwy_kolumn Nazwy wyświetlane w nagłówku; domyślnie names(dane).
#' @param zrodlo Tekst źródła, np. "Opracowanie własne."; NULL / "" ukrywa źródło.
#' @param miejsca_dz Jedna liczba miejsc po przecinku lub wektor o długości ncol(dane).
#' @param wyroznienie "brak", "wiersz", "kolumny", "wiersze".
#' @param kryterium "min" lub "max"; dotyczy trybów "kolumny" i "wiersze".
#' @param kolumny_oceny NULL (wszystkie kolumny liczbowe), nazwy lub numery
#'   kolumn liczbowych porównywanych przy automatycznym wyróżnianiu.
#' @param wyrozniony_wiersz Numer(y) wierszy do pogrubienia w trybie "wiersz".
#'   Dla zgodności z wcześniejszą wersją podanie tego argumentu bez
#'   `wyroznienie` automatycznie aktywuje tryb "wiersz".
#' @param kolor_tekstu Kolor tekstu nagłówka (kod HEX).
#' @param kolor_tla Kolor tła nagłówka (kod HEX).
#' @param rozmiar_czcionki Wielkość czcionki tabeli.
#' @param pelna_szerokosc Czy tabela ma zajmować pełną szerokość (głównie HTML).
#' @param zatrzymaj_pozycje TRUE (domyślnie) umieszcza tabelę w miejscu
#'   wywołania dzięki [H] (`HOLD_position`); FALSE dopuszcza przemieszczanie.
#'   Gdy na stronie brakuje miejsca, tabela może rozpocząć następną stronę.
#' @param format_wyjscia "auto", "html" lub "latex". W zwykłej sesji R
#'   "auto" wybiera HTML; przy Knit do PDF — LaTeX.
#'
#' @return Obiekt tabeli kableExtra gotowy do wyświetlenia w raporcie.
#' @details
#'   * Automatycznie wyróżniane są wszystkie remisy (np. dwa równe minima).
#'   * NA, NaN, Inf i -Inf nie biorą udziału w wyborze minimum/maksimum.
#'   * Porównania wykonywane są na liczbach PRZED zaokrągleniem do wyświetlenia.
#'   * W trybie "wiersze" porównywane wartości muszą mieć porównywalną skalę
#'     i znaczenie. Np. MAE / RMSE (mld USD) i MASE nie powinny być tak
#'     porównywane.
#'
#' @examples
#' wyniki <- data.frame(
#'   Model = c("Naive", "SNaive", "ETS", "ARIMA"),
#'   MAE = c(10.42, 9.31, 8.75, 8.21),
#'   RMSE = c(12.80, 12.01, 11.50, 10.95),
#'   MASE = c(1.08, 0.91, 0.84, 0.80)
#' )
#' tabela_praca(wyniki, "Porównanie modeli", wyroznienie = "kolumny",
#'              kryterium = "min")

tabela_praca <- function(
    dane,
    podpis,
    nazwy_kolumn = names(dane),
    zrodlo = "Opracowanie własne.",
    miejsca_dz = 2,
    wyrozniony_wiersz = NULL,
    kolor_tekstu = "#1B365D",
    kolor_tla = "#EEF2F6",
    rozmiar_czcionki = 10,
    pelna_szerokosc = FALSE,
    zatrzymaj_pozycje = TRUE,
    wyroznienie = "brak",
    kryterium = "min",
    kolumny_oceny = NULL,
    format_wyjscia = "auto"
) {
  # --- 1. Sprawdzenie danych i argumentów --------------------
  if (!is.data.frame(dane) || nrow(dane) < 1L || ncol(dane) < 1L) {
    stop("'dane' musi być niepustą ramką danych (data.frame/tibble).")
  }
  if (!is.character(podpis) || length(podpis) != 1L ||
      is.na(podpis) || !nzchar(podpis)) {
    stop("'podpis' musi być niepustym tekstem.")
  }
  if (!is.character(nazwy_kolumn) ||
      length(nazwy_kolumn) != ncol(dane) || anyNA(nazwy_kolumn)) {
    stop("'nazwy_kolumn' musi zawierać po jednej nazwie na kolumnę.")
  }
  if (!is.numeric(miejsca_dz) ||
      !length(miejsca_dz) %in% c(1L, ncol(dane)) ||
      any(!is.finite(miejsca_dz)) || any(miejsca_dz < 0) ||
      any(miejsca_dz != floor(miejsca_dz))) {
    stop("'miejsca_dz' to nieujemna liczba całkowita lub wektor długości ncol(dane).")
  }

  # Zgodność ze starszą funkcją:
  # tabela_praca(..., wyrozniony_wiersz = 2) nadal pogrubia 2. wiersz.
  if (missing(wyroznienie) && !is.null(wyrozniony_wiersz)) {
    wyroznienie <- "wiersz"
  }
  wyroznienie <- match.arg(
    wyroznienie, c("brak", "wiersz", "kolumny", "wiersze")
  )
  kryterium <- match.arg(kryterium, c("min", "max"))
  format_wyjscia <- match.arg(format_wyjscia, c("auto", "html", "latex"))

  if (format_wyjscia == "auto") {
    format_wyjscia <- if (knitr::is_latex_output()) "latex" else "html"
  }

  if (wyroznienie == "wiersz") {
    if (is.null(wyrozniony_wiersz) ||
        !is.numeric(wyrozniony_wiersz) ||
        length(wyrozniony_wiersz) < 1L ||
        any(!is.finite(wyrozniony_wiersz)) ||
        any(wyrozniony_wiersz != floor(wyrozniony_wiersz)) ||
        any(wyrozniony_wiersz < 1L | wyrozniony_wiersz > nrow(dane))) {
      stop("Dla 'wyroznienie = \"wiersz\"' podaj poprawny 'wyrozniony_wiersz'.")
    }
  }

  # --- 2. Wybór kolumn porównywanych przy min / max ----------
  porownuj <- wyroznienie %in% c("kolumny", "wiersze")
  indeksy <- integer(0)

  if (porownuj) {
    if (is.null(kolumny_oceny)) {
      indeksy <- which(vapply(dane, is.numeric, logical(1)))
    } else if (is.character(kolumny_oceny)) {
      indeksy <- match(kolumny_oceny, names(dane))
    } else if (is.numeric(kolumny_oceny)) {
      indeksy <- kolumny_oceny
    } else {
      stop("'kolumny_oceny' podaj jako nazwy lub numery kolumn liczbowych.")
    }

    if (!length(indeksy) || anyNA(indeksy) ||
        any(!is.finite(indeksy)) || any(indeksy != floor(indeksy)) ||
        any(indeksy < 1 | indeksy > ncol(dane)) ||
        anyDuplicated(indeksy)) {
      stop("'kolumny_oceny' musi wskazywać istniejące, różne kolumny.")
    }
    if (!all(vapply(dane[indeksy], is.numeric, logical(1)))) {
      stop("Porównywać można wyłącznie kolumny liczbowe.")
    }
  }

  # --- 3. Wyznaczenie komórek do pogrubienia -----------------
  pogrub <- matrix(FALSE, nrow = nrow(dane), ncol = ncol(dane))

  if (wyroznienie == "kolumny") {
    for (j in indeksy) {
      x <- dane[[j]]
      dostepne <- which(is.finite(x))
      if (!length(dostepne)) next
      ekstremum <- if (kryterium == "min") {
        min(x[dostepne])
      } else {
        max(x[dostepne])
      }
      pogrub[dostepne, j] <- x[dostepne] == ekstremum
    }
  }

  if (wyroznienie == "wiersze") {
    for (i in seq_len(nrow(dane))) {
      wartosci <- vapply(indeksy, function(j) {
        as.numeric(dane[[j]][i])
      }, numeric(1))
      dostepne <- which(is.finite(wartosci))
      if (!length(dostepne)) next
      ekstremum <- if (kryterium == "min") {
        min(wartosci[dostepne])
      } else {
        max(wartosci[dostepne])
      }
      najlepsze <- dostepne[wartosci[dostepne] == ekstremum]
      pogrub[i, indeksy[najlepsze]] <- TRUE
    }
  }

  # --- 4. Tabela i jednolity styl ----------------------------
  wyrownanie <- ifelse(
    vapply(dane, is.numeric, logical(1)), "r", "l"
  )
  digits_vec <- rep(miejsca_dz, length.out = ncol(dane))

  tab <- kableExtra::kbl(
    dane,
    format = format_wyjscia,
    booktabs = TRUE,
    row.names = FALSE,
    caption = podpis,
    col.names = nazwy_kolumn,
    align = wyrownanie,
    digits = digits_vec,
    format.args = list(decimal.mark = ",", big.mark = " "),
    escape = TRUE
  )

  tab <- kableExtra::kable_styling(
    tab,
    latex_options = if (zatrzymaj_pozycje) "HOLD_position" else "basic",
    full_width = pelna_szerokosc,
    font_size = rozmiar_czcionki,
    position = "center"
  )

  tab <- kableExtra::row_spec(
    tab, 0,
    bold = TRUE,
    color = kolor_tekstu,
    background = kolor_tla
  )

  # --- 5. Pogrubienie wybranych wierszy / komórek -----------
  if (wyroznienie == "wiersz") {
    tab <- kableExtra::row_spec(tab, unique(wyrozniony_wiersz), bold = TRUE)
  }

  if (porownuj) {
    for (j in indeksy) {
      if (any(pogrub[, j])) {
        # column_spec obsługuje logiczny wektor pogrubień po wierszach.
        # Pozostawiamy escape=TRUE, więc specjalne znaki w danych są bezpieczne.
        tab <- kableExtra::column_spec(tab, column = j, bold = pogrub[, j])
      }
    }
  }

  # --- 6. Źródło pod tabelą ---------------------------------
  if (!is.null(zrodlo)) {
    if (!is.character(zrodlo) || length(zrodlo) != 1L || is.na(zrodlo)) {
      stop("'zrodlo' powinno być pojedynczym tekstem, NULL lub pustym tekstem.")
    }
    if (nzchar(zrodlo)) {
      tab <- kableExtra::footnote(
        tab,
        general = zrodlo,
        general_title = "Źródło: ",
        footnote_as_chunk = TRUE,
        threeparttable = (format_wyjscia == "latex"),
        fixed_small_size = TRUE,
        title_format = "italic"
      )
    }
  }

  return(tab)
}

# ===== ORYGINALNY CHUNK: funkcja-wykres-kolowy (linia 874) =====

# ============================================================
# wykres_kolowy() — wykresy do pracy inżynierskiej
# Wymagane pakiety: ggplot2, dplyr, knitr, stringr
# Obsługiwane formaty: PDF (LaTeX) i HTML
#
# Wykresy kołowe i pierścieniowe ze spójną kolorystyką.
# Duże udziały opisujemy wewnątrz segmentów,
# małe udziały — na zewnątrz z liniami prowadzącymi.
#
# Podpis i źródło generowane są automatycznie.
# Nie trzeba ustawiać fig.cap.
# ============================================================

#' Wykres kołowy lub pierścieniowy do raportu naukowego
#'
#' @param dane Ramka danych (data.frame lub tibble).
#' @param podpis Podpis rysunku, numerowany automatycznie w PDF.
#' @param kategoria Nazwa kolumny z nazwami kategorii.
#' @param wartosc Nazwa kolumny z wartościami liczbowymi.
#' @param zrodlo Źródło pod rysunkiem; NULL lub "" ukrywa źródło.
#' @param typ "pierscieniowy" albo "kolowy".
#' @param kolory Wektor kolorów HEX; NULL używa palety raportu.
#' @param sortuj TRUE sortuje kategorie malejąco.
#' @param procenty_legenda TRUE dodaje procenty do legendy.
#' @param procenty_wycinki TRUE pokazuje procenty na dużych segmentach.
#' @param prog_etykiety Granica udziału dla etykiet wewnętrznych,
#'   np. 0.05 oznacza 5%.
#' @param etykiety_zewnetrzne TRUE pokazuje małe udziały poza kołem.
#' @param odstep_etykiet Minimalny pionowy odstęp między zewnętrznymi
#'   etykietami, wyrażony w jednostkach współrzędnych wykresu.
#' @param kolor_linii Kolor linii prowadzących do małych segmentów.
#' @param napis_srodka Opcjonalny napis w środku pierścienia.
#' @param miejsca_dz Liczba miejsc po przecinku.
#' @param kolor_tekstu Kolor tekstu legendy i etykiet zewnętrznych.
#' @param kolor_tla Tło etykiet w trybie "ramka".
#' @param rozmiar_czcionki Podstawowa wielkość tekstu.
#' @param legenda "right", "left", "top", "bottom" albo "none".
#' @param szerokosc Szerokość grafiki w calach.
#' @param wysokosc Wysokość grafiki w calach.
#' @param zatrzymaj_pozycje TRUE używa [H] w LaTeX.
#' @param tytul_legendy Nagłówek legendy; NULL usuwa nagłówek.
#' @param zawijanie_legendy Długość wiersza etykiety legendy.
#' @param styl_etykiet "tekst" lub "ramka" dla dużych segmentów.
#' @param grubosc_obramowania Grubość białych granic segmentów.
#'
#' @return Poza Knit obiekt ggplot; podczas Knit gotowy rysunek
#'   z podpisem i źródłem w PDF albo HTML.
#'
#' @details
#'   * Powtarzające się kategorie są sumowane.
#'   * Udziały obliczane są przed zaokrągleniem.
#'   * Wartości muszą być nieujemne i skończone.
#'   * Procenty dużych segmentów mają biały, pogrubiony tekst.
#'   * Procenty małych segmentów mają linie prowadzące.
#'   * Etykiety zewnętrzne są rozsuwane osobno po obu stronach.
#'   * Kategorie o wartości zero nie mają widocznego segmentu.
#'   * Podpis i źródło nie są częścią obrazu ggplot.
#'   * W jednym chunku wywołujemy funkcję jeden raz.
#'
#' @examples
#' wykres_kolowy(
#'   dane = udzialy,
#'   podpis = "Struktura dochodów federalnych USA",
#'   kategoria = "kategoria",
#'   wartosc = "lacznie"
#' )

wykres_kolowy <- function(
    dane,
    podpis,
    kategoria = "kategoria",
    wartosc = "lacznie",
    zrodlo = "Opracowanie własne.",
    typ = "pierscieniowy",
    kolory = NULL,
    sortuj = TRUE,
    procenty_legenda = FALSE,
    procenty_wycinki = TRUE,
    prog_etykiety = 0.05,
    etykiety_zewnetrzne = TRUE,
    odstep_etykiet = 0.1,
    kolor_linii = "#627A94",
    napis_srodka = NULL,
    miejsca_dz = 1,
    kolor_tekstu = "#1B365D",
    kolor_tla = "#EEF2F6",
    rozmiar_czcionki = 11,
    legenda = "right",
    szerokosc = 7.5,
    wysokosc = 4.8,
    zatrzymaj_pozycje = TRUE,
    tytul_legendy = "Kategoria",
    zawijanie_legendy = 28,
    styl_etykiet = "tekst",
    grubosc_obramowania = 0.8
) {

  # --- 1. Walidacja argumentów -------------------------------

  typ <- match.arg(
    typ, c("pierscieniowy", "kolowy")
  )

  legenda <- match.arg(
    legenda, c("right", "left", "top", "bottom", "none")
  )

  styl_etykiet <- match.arg(
    styl_etykiet, c("tekst", "ramka")
  )

  if (!is.data.frame(dane) || nrow(dane) < 1L) {
    stop("'dane' musi być niepustą ramką danych.")
  }

  if (!all(c(kategoria, wartosc) %in% names(dane))) {
    stop("Brakuje wymaganych kolumn w 'dane'.")
  }

  if (!is.numeric(dane[[wartosc]])) {
    stop("Kolumna wartości musi być liczbowa.")
  }

  if (anyNA(dane[[kategoria]]) ||
      any(!nzchar(trimws(as.character(dane[[kategoria]]))))) {
    stop("Nazwy kategorii nie mogą być puste.")
  }

  if (any(!is.finite(dane[[wartosc]])) ||
      any(dane[[wartosc]] < 0)) {
    stop("Wartości muszą być nieujemne i skończone.")
  }

  if (!is.character(podpis) ||
      length(podpis) != 1L ||
      is.na(podpis) || !nzchar(podpis)) {
    stop("'podpis' musi być niepustym tekstem.")
  }

  if (!is.null(zrodlo) &&
      (!is.character(zrodlo) ||
       length(zrodlo) != 1L || is.na(zrodlo))) {
    stop("'zrodlo' musi być tekstem, NULL lub ''.")
  }

  if (!is.numeric(miejsca_dz) ||
      length(miejsca_dz) != 1L ||
      !is.finite(miejsca_dz) ||
      miejsca_dz < 0 ||
      miejsca_dz != floor(miejsca_dz)) {
    stop("'miejsca_dz' musi być liczbą całkowitą >= 0.")
  }

  if (!is.numeric(prog_etykiety) ||
      length(prog_etykiety) != 1L ||
      !is.finite(prog_etykiety) ||
      prog_etykiety < 0 ||
      prog_etykiety > 1) {
    stop("'prog_etykiety' musi należeć do [0, 1].")
  }

  if (!is.numeric(odstep_etykiet) ||
      length(odstep_etykiet) != 1L ||
      !is.finite(odstep_etykiet) ||
      odstep_etykiet <= 0) {
    stop("'odstep_etykiet' musi być dodatnią liczbą.")
  }

  if (!is.numeric(szerokosc) ||
      !is.numeric(wysokosc) ||
      length(szerokosc) != 1L ||
      length(wysokosc) != 1L ||
      !is.finite(szerokosc) ||
      !is.finite(wysokosc) ||
      szerokosc <= 0 || wysokosc <= 0) {
    stop("Wymiary wykresu muszą być dodatnie.")
  }

  if (!is.numeric(grubosc_obramowania) ||
      length(grubosc_obramowania) != 1L ||
      !is.finite(grubosc_obramowania) ||
      grubosc_obramowania < 0) {
    stop("'grubosc_obramowania' musi być nieujemna.")
  }

  if (!is.numeric(zawijanie_legendy) ||
      length(zawijanie_legendy) != 1L ||
      !is.finite(zawijanie_legendy) ||
      zawijanie_legendy < 10) {
    stop("'zawijanie_legendy' musi być liczbą >= 10.")
  }

  # --- 2. Przygotowanie danych -------------------------------

  # Pobieramy nazwy kategorii oraz odpowiadające im wartości.
  # Powtarzające się kategorie łączymy przez sumowanie.

  pozycje <- data.frame(
    kategoria = as.character(dane[[kategoria]]),
    wartosc = dane[[wartosc]]
  )

  kolejnosc <- unique(pozycje$kategoria)

  pozycje <- pozycje |>
    dplyr::group_by(kategoria) |>
    dplyr::summarise(
      wartosc = sum(wartosc),
      .groups = "drop"
    )

  if (sortuj) {

    pozycje <- pozycje |>
      dplyr::arrange(dplyr::desc(wartosc))

  } else {

    pozycje <- pozycje[
      match(kolejnosc, pozycje$kategoria), ,
      drop = FALSE
    ]
  }

  # --- 3. Obliczenie udziałów -------------------------------

  # Udział = wartość kategorii / suma wszystkich wartości.
  #
  # Do geometrii wykorzystujemy wartości niezaokrąglone.
  # Zaokrąglamy jedynie tekst procentowy.

  suma <- sum(pozycje$wartosc)

  if (!is.finite(suma) || suma <= 0) {
    stop("Suma wartości musi być dodatnia.")
  }

  pozycje$udzial <- pozycje$wartosc / suma

  pozycje$procent <- paste0(
    formatC(
      100 * pozycje$udzial,
      format = "f",
      digits = miejsca_dz,
      decimal.mark = ","
    ),
    "%"
  )

  nazwy <- pozycje$kategoria

  pozycje$kategoria <- factor(
    pozycje$kategoria,
    levels = nazwy
  )

  # --- 4. Kolorystyka ---------------------------------------

  # Priorytet:
  # 1. Kolory podane przez użytkownika.
  # 2. Obiekt paleta z R Markdown.
  # 3. Domyślna paleta finansowa A.

  if (is.null(kolory)) {

    kolory <- get0(
      "paleta",
      inherits = TRUE,
      ifnotfound = c(
        "#1B365D", "#D97724", "#2E6F40",
        "#8C2D19", "#4A7C9B", "#E5B25D",
        "#5C5346", "#6B8E23", "#8E6C8A",
        "#A3B18A"
      )
    )
  }

  if (!is.character(kolory) || anyNA(kolory)) {
    stop("'kolory' musi być wektorem kolorów.")
  }

  if (!is.null(names(kolory)) &&
      all(nzchar(names(kolory)))) {

    if (!all(nazwy %in% names(kolory))) {
      stop("Brakuje kolorów dla niektórych kategorii.")
    }

    paleta_wykresu <- kolory[nazwy]

  } else {

    if (length(kolory) < length(nazwy)) {
      stop("Za mało kolorów dla kategorii.")
    }

    paleta_wykresu <- stats::setNames(
      unname(kolory[seq_along(nazwy)]),
      nazwy
    )
  }

  # --- 5. Obliczenie geometrii segmentów --------------------

  # Zamiast coord_polar() wyznaczamy współrzędne koła
  # bezpośrednio w układzie kartezjańskim.
  #
  # Umożliwia to precyzyjne rysowanie linii prowadzących.
  #
  # Kąt 0 znajduje się na godzinie 12.
  # Kąt rośnie zgodnie z ruchem wskazówek zegara.
  #
  # Zachowujemy kolejność wycinków ze starszego
  # wykresu, w którym geom_col() stosował
  # odwrotną kolejność układania kategorii.

  pozycje$koniec <- 1 - cumsum(pozycje$udzial) +
    pozycje$udzial

  pozycje$poczatek <- pozycje$koniec -
    pozycje$udzial

  pozycje$kat_poczatek <- 2 * pi * pozycje$poczatek
  pozycje$kat_koniec <- 2 * pi * pozycje$koniec

  pozycje$kat_srodek <- (
    pozycje$kat_poczatek +
    pozycje$kat_koniec
  ) / 2

  # Promień zewnętrzny zawsze wynosi 1.
  # W trybie pierścieniowym pozostawiamy pusty środek.

  r_zewn <- 1
  r_wewn <- if (typ == "pierscieniowy") 0.50 else 0

  # Tworzymy wielokąty reprezentujące wycinki.
  # Każdy wycinek składa się z punktów
  # na okręgu zewnętrznym i wewnętrznym.

  segmenty <- lapply(seq_len(nrow(pozycje)), function(i) {

    if (pozycje$udzial[i] <= 0) {
      return(NULL)
    }

    katy <- seq(
      pozycje$kat_poczatek[i],
      pozycje$kat_koniec[i],
      length.out = 181L
    )

    if (r_wewn > 0) {

      x <- c(
        r_zewn * sin(katy),
        r_wewn * sin(rev(katy))
      )

      y <- c(
        r_zewn * cos(katy),
        r_wewn * cos(rev(katy))
      )

    } else {

      x <- c(0, r_zewn * sin(katy), 0)
      y <- c(0, r_zewn * cos(katy), 0)
    }

    data.frame(
      kategoria = pozycje$kategoria[i],
      x = x,
      y = y
    )
  })

  segmenty <- do.call(rbind, segmenty)

  # --- 6. Pozycje procentów wewnątrz wycinków ---------------

  # Etykieta znajduje się na dwusiecznej kąta wycinka.
  # Wykorzystujemy środek szerokości pierścienia.

  r_etykiety <- (r_wewn + r_zewn) / 2

  pozycje$x_wewn <- r_etykiety *
    sin(pozycje$kat_srodek)

  pozycje$y_wewn <- r_etykiety *
    cos(pozycje$kat_srodek)

  duze <- pozycje |>
    dplyr::filter(
      udzial >= prog_etykiety,
      udzial > 0
    )

  # --- 7. Pozycje małych etykiet na zewnątrz ----------------

  # Wybieramy kategorie o udziałach poniżej progu.
  # Przykład:
  #
  # 49,7% -> etykieta wewnętrzna
  #  2,5% -> etykieta zewnętrzna
  #
  # Linie prowadzące zaczynają się przy danym wycinku,
  # wychodzą poza okrąg i kończą obok napisu.

  male <- pozycje |>
    dplyr::filter(
      udzial < prog_etykiety,
      udzial > 0
    )

  if (nrow(male) > 0L) {

    male <- male |>
      dplyr::mutate(
        strona = ifelse(
          sin(kat_srodek) >= 0,
          "prawa",
          "lewa"
        ),

        # Początek linii tuż poza okręgiem.
        x_start = 1.01 * sin(kat_srodek),
        y_start = 1.01 * cos(kat_srodek),

        # Punkt załamania linii.
        x_zalamanie = 1.12 * sin(kat_srodek),
        y_zalamanie = 1.12 * cos(kat_srodek),

        # Koniec linii i miejsce tekstu.
        x_koniec = ifelse(
          strona == "prawa", 1.19, -1.19
        ),

        x_napis = ifelse(
          strona == "prawa", 1.24, -1.24
        ),

        hjust_napis = ifelse(
          strona == "prawa", 0, 1
        ),

        y_napis = y_start * 1.14
      )

    # Rozsuwamy etykiety osobno po lewej i prawej stronie.
    # Ich kolejność pionowa odpowiada kolejności wycinków.
    #
    # Dzięki temu linie nie muszą się krzyżować,
    # a małe wartości nie nachodzą na siebie.

    for (bok in c("prawa", "lewa")) {

      idx <- which(male$strona == bok)

      if (length(idx) == 0L) next

      idx <- idx[
        order(male$y_start[idx], decreasing = TRUE)
      ]

      # Maksymalny zakres etykiet: od -1,2 do 1,2.
      # Dla większej liczby etykiet odstęp jest zmniejszany.

      odstep <- min(
        odstep_etykiet,
        2.4 / max(1, length(idx) - 1L)
      )

      pozycje_y <- pmax(
        -1.2,
        pmin(1.2, male$y_napis[idx])
      )

      if (length(idx) > 1L) {

        for (j in 2:length(idx)) {

          pozycje_y[j] <- min(
            pozycje_y[j],
            pozycje_y[j - 1L] - odstep
          )
        }
      }

      # W razie potrzeby przesuwamy cały zestaw etykiet,
      # aby zmieścił się w dostępnym obszarze.

      if (min(pozycje_y) < -1.2) {

        pozycje_y <- pozycje_y +
          (-1.2 - min(pozycje_y))
      }

      if (max(pozycje_y) > 1.2) {

        pozycje_y <- pozycje_y -
          (max(pozycje_y) - 1.2)
      }

      male$y_napis[idx] <- pozycje_y
    }
  }

  # --- 8. Przygotowanie legendy -----------------------------

  # Długie nazwy kategorii zawijamy w legendzie.
  # Nie zmieniamy przy tym nazw w ramce danych.

  nazwy_legendy <- stringr::str_wrap(
    nazwy,
    width = zawijanie_legendy
  )

  etykiety_legendy <- if (procenty_legenda) {

    paste0(
      nazwy_legendy,
      " (",
      pozycje$procent,
      ")"
    )

  } else {
    nazwy_legendy
  }

  # --- 9. Generowanie pierścienia ---------------------------

  # geom_polygon() rysuje wycinki w wyliczonych
  # wcześniej współrzędnych.
  #
  # coord_fixed() zachowuje rzeczywiste proporcje koła.
  # Białe obramowanie oddziela kategorie.

  p <- ggplot2::ggplot(
    segmenty,
    ggplot2::aes(
      x = x,
      y = y,
      group = kategoria,
      fill = kategoria
    )
  ) +

    ggplot2::geom_polygon(
      colour = "white",
      linewidth = grubosc_obramowania
    ) +

    ggplot2::coord_fixed(
      xlim = c(-1.67, 1.67),
      ylim = c(-1.32, 1.32),
      expand = FALSE,
      clip = "off"
    ) +

    ggplot2::scale_fill_manual(
      values = paleta_wykresu,
      breaks = nazwy,
      labels = etykiety_legendy,
      drop = FALSE
    ) +

    ggplot2::labs(
      fill = tytul_legendy
    ) +

    ggplot2::theme_void(
      base_size = rozmiar_czcionki
    ) +

    ggplot2::theme(
      text = ggplot2::element_text(
        colour = kolor_tekstu
      ),

      legend.position = legenda,

      legend.title = ggplot2::element_text(
        size = rozmiar_czcionki,
        face = "bold",
        colour = kolor_tekstu
      ),

      legend.text = ggplot2::element_text(
        size = rozmiar_czcionki * 0.92,
        colour = kolor_tekstu,
        lineheight = 1
      ),

      legend.key.width = grid::unit(0.5, "cm"),
      legend.key.height = grid::unit(0.52, "cm"),
      legend.spacing.y = grid::unit(0.08, "cm"),

      plot.margin = ggplot2::margin(
        5, 8, 5, 8
      )
    )

  # --- 10. Procenty na dużych segmentach --------------------

  # Duże segmenty oznaczamy białym pogrubionym tekstem.
  # Jest to ten sam styl, który był stosowany
  # w pierwszym wariancie wykresów finansowych.

  if (procenty_wycinki && nrow(duze) > 0L) {

    if (styl_etykiet == "tekst") {

      p <- p +
        ggplot2::geom_text(
          data = duze,
          ggplot2::aes(
            x = x_wewn,
            y = y_wewn,
            label = procent
          ),
          inherit.aes = FALSE,
          colour = "white",
          fontface = "bold",
          size = 3.5,
          show.legend = FALSE
        )

    } else {

      p <- p +
        ggplot2::geom_label(
          data = duze,
          ggplot2::aes(
            x = x_wewn,
            y = y_wewn,
            label = procent
          ),
          inherit.aes = FALSE,
          fill = kolor_tla,
          colour = kolor_tekstu,
          fontface = "bold",
          size = 3.2,
          label.size = 0,
          show.legend = FALSE
        )
    }
  }

  # --- 11. Linie prowadzące do małych segmentów -------------

  # Każda linia ma dwa odcinki:
  #
  # 1. Krótki odcinek wychodzący na zewnątrz koła.
  # 2. Odcinek biegnący do pozycji etykiety.
  #
  # Ten sposób ułatwia rozróżnienie sąsiednich
  # bardzo małych segmentów.

  if (etykiety_zewnetrzne && nrow(male) > 0L) {

    p <- p +

      # Pierwszy odcinek: wyjście z wycinka.
      ggplot2::geom_segment(
        data = male,
        ggplot2::aes(
          x = x_start,
          y = y_start,
          xend = x_zalamanie,
          yend = y_zalamanie
        ),
        inherit.aes = FALSE,
        colour = kolor_linii,
        linewidth = 0.3
      ) +

      # Drugi odcinek: połączenie z etykietą.
      ggplot2::geom_segment(
        data = male,
        ggplot2::aes(
          x = x_zalamanie,
          y = y_zalamanie,
          xend = x_koniec,
          yend = y_napis
        ),
        inherit.aes = FALSE,
        colour = kolor_linii,
        linewidth = 0.4
      ) +

      # Procent poza kołem.
      ggplot2::geom_text(
        data = male,
        ggplot2::aes(
          x = x_napis,
          y = y_napis,
          label = procent,
          hjust = hjust_napis
        ),
        inherit.aes = FALSE,
        colour = kolor_tekstu,
        fontface = "bold",
        size = 3.5,
        show.legend = FALSE
      )
  }

  # --- 12. Opcjonalny napis centralny -----------------------

  # Domyślnie środek pierścienia pozostaje pusty.
  # Napis można włączyć argumentem napis_srodka.

  if (
    typ == "pierscieniowy" &&
    !is.null(napis_srodka) &&
    length(napis_srodka) == 1L &&
    !is.na(napis_srodka) &&
    nzchar(napis_srodka)
  ) {

    p <- p +
      ggplot2::annotate(
        "text",
        x = 0,
        y = 0,
        label = napis_srodka,
        colour = kolor_tekstu,
        fontface = "bold",
        size = rozmiar_czcionki / 3
      )
  }

  # --- 13. Renderowanie w R Markdown ------------------------

  # Poza Knit zwracamy zwykły obiekt ggplot.
  # Podczas Knit zapisujemy wykres do pliku i tworzymy
  # numerowany podpis, bez konieczności używania fig.cap.

  pdf <- knitr::is_latex_output()
  html <- knitr::is_html_output()

  if (!pdf && !html) {
    return(p)
  }

  rozszerzenie <- if (pdf) "pdf" else "png"

  sciezka <- knitr::fig_path(
    rozszerzenie,
    number = 1L
  )

  dir.create(
    dirname(sciezka),
    recursive = TRUE,
    showWarnings = FALSE
  )

  if (pdf) {

    # PDF wektorowy zachowuje ostrość podczas skalowania.

    ggplot2::ggsave(
      filename = sciezka,
      plot = p,
      device = grDevices::cairo_pdf,
      width = szerokosc,
      height = wysokosc,
      units = "in",
      bg = "white"
    )

  } else {

    # PNG przeznaczony do raportu HTML.

    ggplot2::ggsave(
      filename = sciezka,
      plot = p,
      device = "png",
      width = szerokosc,
      height = wysokosc,
      units = "in",
      dpi = 180,
      bg = "white"
    )
  }

  # --- 14. Funkcje zabezpieczające podpisy ------------------

  # Specjalne znaki LaTeX, takie jak % lub _,
  # nie mogą pozostać niezmienione w podpisie.

  escape_latex <- function(x) {

    slownik <- c(
      "\\" = "\\textbackslash{}",
      "{" = "\\{",
      "}" = "\\}",
      "#" = "\\#",
      "$" = "\\$",
      "%" = "\\%",
      "&" = "\\&",
      "_" = "\\_",
      "~" = "\\textasciitilde{}",
      "^" = "\\textasciicircum{}"
    )

    znaki <- strsplit(x, "", fixed = TRUE)[[1]]
    zamiany <- slownik[znaki]

    do_zamiany <- !is.na(zamiany)

    znaki[do_zamiany] <- unname(
      zamiany[do_zamiany]
    )

    paste0(znaki, collapse = "")
  }

  escape_html <- function(x) {
    x <- gsub("&", "&amp;", x, fixed = TRUE)
    x <- gsub("<", "&lt;", x, fixed = TRUE)
    x <- gsub(">", "&gt;", x, fixed = TRUE)
    x <- gsub('"', "&quot;", x, fixed = TRUE)
    x
  }

  # --- 15. Podpis, źródło i identyfikator --------------------

  # Identyfikator rysunku pobieramy z nazwy chunka.

  identyfikator <- knitr::opts_current$get("label")

  identyfikator <- gsub(
    "[^A-Za-z0-9_-]",
    "-",
    identyfikator
  )

  pokaz_zrodlo <- !is.null(zrodlo) && nzchar(zrodlo)

  if (pdf) {

    # W PDF stosujemy środowisko figure.
    # Opcja H ogranicza przenoszenie rysunku.

    pozycja <- if (zatrzymaj_pozycje) {
      "H"
    } else {
      "htbp"
    }

    zrodlo_latex <- if (pokaz_zrodlo) {
      paste0(
        "{\\footnotesize\\itshape Źródło: ",
        escape_latex(zrodlo),
        "\\par}\n"
      )
    } else {
      ""
    }

    wynik <- paste0(
      "\n\\begin{figure}[", pozycja, "]\n",
      "\\centering\n",
      "\\includegraphics[width=0.99\\linewidth]{",
      gsub("\\", "/", sciezka, fixed = TRUE),
      "}\n",
      "\\caption{", escape_latex(podpis), "}\n",
      "\\label{fig:", identyfikator, "}\n",
      zrodlo_latex,
      "\\end{figure}\n"
    )

  } else {

    # W HTML tworzymy element figure z podpisem.

    zrodlo_html <- if (pokaz_zrodlo) {
      paste0(
        "<div><small><em>Źródło: ",
        escape_html(zrodlo),
        "</em></small></div>"
      )
    } else {
      ""
    }

    wynik <- paste0(
      '\n<figure id="fig-', identyfikator,
      '" style="text-align:center;">\n',
      '<img src="', escape_html(sciezka),
      '" alt="', escape_html(podpis),
      '" style="max-width:99%;height:auto;">\n',
      "<figcaption>",
      escape_html(podpis),
      zrodlo_html,
      "</figcaption>\n",
      "</figure>\n"
    )
  }

  # --- 16. Zwrócenie gotowego rysunku -----------------------

  # asis_output() przekazuje gotowy kod LaTeX/HTML
  # bezpośrednio do dokumentu.
  #
  # Nie należy dodatkowo wywoływać cat().

  return(
    knitr::asis_output(
      paste0("\n", wynik, "\n")
    )
  )
}

# ===== ORYGINALNY CHUNK: funkcje-wykresow-eda (linia 1797) =====
# ============================================================
# FUNKCJE WIZUALIZACYJNE — ANALIZA EDA
# ============================================================
# Ten chunk DEFINIUJE trzy funkcje, nie rysuje wykresów:
#   renderuj_rysunki_pracy() — zapis, podpisy i źródła PDF/HTML,
#   wykres_szeregow()       — miesięczne przebiegi historyczne,
#   wykres_sezonowosci()    — profile sezonowe z wyróżnieniem roku.
#
# Wymagane: ggplot2, dplyr, knitr, scales, obiekty `wyglad`
# i `motyw_szeregow` z wcześniejszych chunków raportu.
# Nie trzeba podawać fig.cap w chunkach wywołujących.
# ============================================================


# ============================================================
# 1. renderuj_rysunki_pracy() — wspólny mechanizm wyjścia
# ============================================================

#' Osadzanie i numerowanie wykresów w raporcie (PDF/HTML)
#'
#' @param wykresy Niepusta lista obiektów ggplot.
#' @param podpis Podpis rysunku; kolejne części dostają numer części.
#' @param zrodlo Źródło pod rysunkiem; NULL lub "" ukrywa źródło.
#' @param szerokosc Szerokość pliku graficznego w calach.
#' @param wysokosc Wysokość pliku graficznego w calach.
#' @param zatrzymaj_pozycje TRUE używa środowiska figure[H] w PDF.
#'
#' @return Podczas Knit: kod LaTeX/HTML klasy asis_output;
#'   poza Knit: ggplot albo lista ggplotów.
#'
#' @details
#'   * Pliki PDF zawierają grafikę wektorową.
#'   * Każda część otrzymuje własny podpis, numer i źródło.
#'   * Funkcja nie korzysta z fig.cap, aby uniknąć dwóch podpisów.
#'   * Rysunki umieszczane są kolejno w miejscu wywołania.

renderuj_rysunki_pracy <- function(
    wykresy,
    podpis,
    zrodlo = "Opracowanie własne.",
    szerokosc = 7,
    wysokosc = 4.8,
    zatrzymaj_pozycje = TRUE
) {
  # --- 1. Kontrola argumentów -------------------------------
  if (!is.list(wykresy) || length(wykresy) == 0L ||
      !all(vapply(wykresy, inherits, logical(1), "ggplot"))) {
    stop("'wykresy' musi być niepustą listą obiektów ggplot.")
  }
  if (!is.character(podpis) || length(podpis) != 1L ||
      is.na(podpis) || !nzchar(podpis)) {
    stop("'podpis' musi być niepustym tekstem.")
  }
  if (!is.null(zrodlo) &&
      (!is.character(zrodlo) || length(zrodlo) != 1L || is.na(zrodlo))) {
    stop("'zrodlo' musi być tekstem, NULL albo ''.")
  }
  if (!is.numeric(szerokosc) || !is.numeric(wysokosc) ||
      length(szerokosc) != 1L || length(wysokosc) != 1L ||
      !is.finite(szerokosc) || !is.finite(wysokosc) ||
      szerokosc <= 0 || wysokosc <= 0) {
    stop("'szerokosc' i 'wysokosc' muszą być dodatnie.")
  }

  # --- 2. Rozpoznanie docelowego formatu --------------------
  pdf <- knitr::is_latex_output()
  html <- knitr::is_html_output()
  if (!pdf && !html) {
    if (length(wykresy) == 1L) return(wykresy[[1L]])
    return(wykresy)
  }

  # --- 3. Bezpieczne podpisy PDF i HTML ---------------------
  escape_latex <- function(x) {
    slownik <- c(
      "\\" = "\\textbackslash{}", "{" = "\\{", "}" = "\\}",
      "#" = "\\#", "$" = "\\$", "%" = "\\%", "&" = "\\&",
      "_" = "\\_", "~" = "\\textasciitilde{}",
      "^" = "\\textasciicircum{}"
    )
    znaki <- strsplit(x, "", fixed = TRUE)[[1L]]
    zamiany <- unname(slownik[znaki])
    do_zamiany <- !is.na(zamiany)
    znaki[do_zamiany] <- zamiany[do_zamiany]
    paste0(znaki, collapse = "")
  }
  escape_html <- function(x) {
    x <- gsub("&", "&amp;", x, fixed = TRUE)
    x <- gsub("<", "&lt;", x, fixed = TRUE)
    x <- gsub(">", "&gt;", x, fixed = TRUE)
    gsub('"', "&quot;", x, fixed = TRUE)
  }

  # --- 4. Identyfikatory i zapis kolejnych rysunków ---------
  etykieta_chunka <- knitr::opts_current$get("label")
  etykieta_chunka <- gsub("[^A-Za-z0-9_-]", "-", etykieta_chunka)
  liczba_rysunkow <- length(wykresy)
  fragmenty <- character(liczba_rysunkow)

  for (i in seq_along(wykresy)) {
    podpis_i <- if (liczba_rysunkow == 1L) podpis else
      sprintf("%s (część %d z %d)", podpis, i, liczba_rysunkow)
    rozszerzenie <- if (pdf) "pdf" else "png"
    sciezka <- knitr::fig_path(rozszerzenie, number = i)
    dir.create(dirname(sciezka), recursive = TRUE, showWarnings = FALSE)

    if (pdf) {
      ggplot2::ggsave(
        filename = sciezka, plot = wykresy[[i]],
        device = grDevices::cairo_pdf,
        width = szerokosc, height = wysokosc, units = "in", bg = "white"
      )
    } else {
      ggplot2::ggsave(
        filename = sciezka, plot = wykresy[[i]], device = "png",
        width = szerokosc, height = wysokosc, units = "in",
        dpi = 180, bg = "white"
      )
    }

    id_rysunku <- paste0(etykieta_chunka, "-", i)
    pokaz_zrodlo <- !is.null(zrodlo) && nzchar(zrodlo)

    # --- 5. Numerowany rysunek LaTeX ------------------------
    if (pdf) {
      pozycja <- if (zatrzymaj_pozycje) "H" else "htbp"
      zrodlo_latex <- if (pokaz_zrodlo) paste0(
        "{\\footnotesize\\itshape Źródło: ",
        escape_latex(zrodlo), "\\par}\n"
      ) else ""
      fragmenty[i] <- paste0(
        "\n\\begin{figure}[", pozycja, "]\n",
        "\\centering\n",
        "\\includegraphics[width=0.98\\linewidth,",
        "height=0.75\\textheight,keepaspectratio]{",
        chartr("\\", "/", sciezka), "}\n",
        "\\caption{", escape_latex(podpis_i), "}\n",
        "\\label{fig:", id_rysunku, "}\n",
        zrodlo_latex,
        "\\end{figure}\n"
      )
    } else {
      # --- 6. Rysunek z podpisem w HTML ---------------------
      zrodlo_html <- if (pokaz_zrodlo) paste0(
        "<div><small><em>Źródło: ",
        escape_html(zrodlo), "</em></small></div>"
      ) else ""
      fragmenty[i] <- paste0(
        '\n<figure id="fig-', id_rysunku,
        '" style="text-align:center;">\n',
        '<img src="', escape_html(sciezka), '" alt="',
        escape_html(podpis_i),
        '" style="max-width:98%;height:auto;">\n',
        "<figcaption>", escape_html(podpis_i),
        zrodlo_html, "</figcaption>\n</figure>\n"
      )
    }
  }

  # --- 7. Przekazanie rysunków do dokumentu -----------------
  knitr::asis_output(paste(fragmenty, collapse = "\n\n"))
}


# ============================================================
# 2. wykres_szeregow() — przebiegi historyczne
# ============================================================

#' Miesięczne przebiegi szeregów hierarchicznych
#'
#' @param dane Ramka z: miesiac (Date), mld_usd, panel, id_wezla.
#' @param podpis Podpis całej serii rysunków.
#' @param zrodlo Źródło pod rysunkami.
#' @param data_walidacji Pierwszy miesiąc walidacji (Date), NULL wyłącza.
#' @param id_wezlow Wektor ID do pokazania; NULL oznacza wszystkie.
#' @param kolumny Liczba paneli w wierszu, domyślnie 2.
#' @param wiersze Liczba wierszy paneli na rysunku, domyślnie 2.
#' @param skale "free_y", "fixed", "free_x" lub "free".
#' @param kolor_linii Kolor linii historycznej (jeden we wszystkich panelach).
#' @param kolor_walidacji Kolor tła okresu walidacji.
#' @param kolor_granicy Kolor przerywanej granicy trening/walidacja.
#' @param grubosc_linii Grubość linii obserwacji.
#' @param zaznacz_walidacje TRUE włącza oznaczenie walidacji.
#' @param rozmiar_czcionki Bazowy rozmiar tekstu.
#' @param szerokosc Szerokość grafiki w calach.
#' @param wysokosc Wysokość grafiki w calach.
#' @param zatrzymaj_pozycje TRUE umieszcza rysunek w figure[H].
#'
#' @return Gotowy ggplot lub numerowane rysunki PDF/HTML.
#'
#' @details
#'   * W każdym panelu pokazujemy jeden szereg.
#'   * Kolor historycznych obserwacji pozostaje jednolity.
#'   * Zacienienie walidacji nie zasłania linii obserwacji.
#'   * Osobne skale Y pokazują zmienność także małych kategorii.
#'   * Funkcja nie zmienia i nie agreguje danych.
#'
#' @examples
#' wykres_szeregow(historia,
#'   data_walidacji = pierwszy_miesiac_walidacji)

wykres_szeregow <- function(
    dane,
    podpis = "Miesięczne wpływy w węzłach hierarchii",
    zrodlo = "Opracowanie własne na podstawie danych U.S. Treasury.",
    data_walidacji = NULL,
    id_wezlow = NULL,
    kolumny = wyglad$wykres$kolumny,
    wiersze = wyglad$wykres$wiersze,
    skale = "free_y",
    kolor_linii = wyglad$kolory$obserwacje,
    kolor_walidacji = wyglad$kolory$walidacja,
    kolor_granicy = wyglad$kolory$granica,
    grubosc_linii = wyglad$wykres$grubosc_linii,
    zaznacz_walidacje = TRUE,
    rozmiar_czcionki = 10,
    szerokosc = 7,
    wysokosc = 4.8,
    zatrzymaj_pozycje = TRUE
) {
  # --- 1. Sprawdzenie poprawności danych --------------------
  wymagane <- c("miesiac", "mld_usd", "panel", "id_wezla")
  if (!is.data.frame(dane) || nrow(dane) < 1L ||
      !all(wymagane %in% names(dane))) {
    stop("Niepoprawne dane dla wykresu szeregów.")
  }
  if (!inherits(dane$miesiac, "Date") ||
      !is.numeric(dane$mld_usd) ||
      anyNA(dane$miesiac) || anyNA(dane$panel) ||
      anyNA(dane$id_wezla) || any(!is.finite(dane$mld_usd))) {
    stop("Niepoprawne typy danych lub brakujące wartości.")
  }
  skale <- match.arg(skale, c("free_y", "fixed", "free_x", "free"))
  if (!is.numeric(kolumny) || !is.numeric(wiersze) ||
      length(kolumny) != 1L || length(wiersze) != 1L ||
      any(!is.finite(c(kolumny, wiersze))) ||
      any(c(kolumny, wiersze) < 1) ||
      any(c(kolumny, wiersze) != floor(c(kolumny, wiersze)))) {
    stop("'kolumny' i 'wiersze' muszą być dodatnimi liczbami całkowitymi.")
  }
  if (!is.null(data_walidacji) &&
      (!inherits(data_walidacji, "Date") ||
       length(data_walidacji) != 1L || is.na(data_walidacji))) {
    stop("'data_walidacji' musi być pojedynczym obiektem Date.")
  }

  # --- 2. Wybór węzłów i podział na rysunki -----------------
  if (!is.null(id_wezlow)) {
    dane <- dplyr::filter(dane, id_wezla %in% id_wezlow)
    if (nrow(dane) == 0L) stop("Nie znaleziono wskazanych węzłów.")
  }
  identyfikatory <- sort(unique(dane$id_wezla))
  liczba_paneli <- kolumny * wiersze
  zestawy <- split(
    identyfikatory,
    ceiling(seq_along(identyfikatory) / liczba_paneli)
  )

  # --- 3. Generowanie kolejnych wykresów -------------------
  rysunki <- lapply(zestawy, function(ids) {
    wybrane <- dplyr::filter(dane, id_wezla %in% ids)
    p <- ggplot2::ggplot(
      wybrane, ggplot2::aes(x = miesiac, y = mld_usd)
    )

    # Zacienienie i granicę walidacji rysujemy pod danymi.
    if (zaznacz_walidacje && !is.null(data_walidacji)) {
      p <- p +
        ggplot2::annotate(
          "rect", xmin = data_walidacji,
          xmax = max(wybrane$miesiac) + 16,
          ymin = -Inf, ymax = Inf, fill = kolor_walidacji
        ) +
        ggplot2::geom_vline(
          xintercept = data_walidacji,
          colour = kolor_granicy,
          linetype = "dashed", linewidth = 0.35
        )
    }

    # Jeden granatowy kolor w całej hierarchii: kolor nie koduje węzła.
    p +
      ggplot2::geom_line(
        colour = kolor_linii, linewidth = grubosc_linii
      ) +
      ggplot2::facet_wrap(
        ggplot2::vars(panel), scales = skale, ncol = kolumny,
        labeller = ggplot2::labeller(
          panel = ggplot2::label_wrap_gen(
            width = wyglad$wykres$zawijanie_etykiet
          )
        )
      ) +
      ggplot2::scale_x_date(
        date_labels = "%Y", breaks = scales::breaks_pretty(n = 4)
      ) +
      ggplot2::scale_y_continuous(
        labels = scales::label_number(decimal.mark = ",", big.mark = " ")
      ) +
      ggplot2::labs(x = NULL, y = "mld USD") +
      motyw_szeregow +
      ggplot2::theme(
        text = ggplot2::element_text(
          size = rozmiar_czcionki, colour = wyglad$kolory$tekst
        ),
        legend.position = "none"
      )
  })

  # --- 4. Podpisy, źródła i numeracja -----------------------
  renderuj_rysunki_pracy(
    wykresy = rysunki, podpis = podpis, zrodlo = zrodlo,
    szerokosc = szerokosc, wysokosc = wysokosc,
    zatrzymaj_pozycje = zatrzymaj_pozycje
  )
}


# ============================================================
# 3. wykres_sezonowosci() — profile sezonowe
# ============================================================

#' Sezonowe przebiegi miesięczne z wyróżnieniem najnowszego roku
#'
#' @param dane Ramka z: nr_miesiaca, rok, mld_usd, panel, id_wezla.
#' @param podpis Podpis rysunku.
#' @param zrodlo Źródło pod rysunkiem.
#' @param id_wezlow Wektor ID węzłów; NULL oznacza wszystkie.
#' @param kolumny Liczba paneli w wierszu.
#' @param wiersze Liczba rzędów paneli na rysunku.
#' @param skale "free_y", "fixed", "free_x" lub "free".
#' @param kolory Gradient dwóch lub więcej kolorów.
#' @param grubosc_linii Grubość standardowej linii rocznej.
#' @param wyroznij_najnowszy_rok TRUE wyróżnia ostatni rok z danych.
#' @param mnoznik_grubosci Mnożnik grubości linii ostatniego roku.
#' @param przezroczystosc_starszych Alpha linii starszych roczników.
#' @param rozmiar_czcionki Rozmiar tekstu.
#' @param szerokosc Szerokość rysunku w calach.
#' @param wysokosc Wysokość rysunku w calach.
#' @param zatrzymaj_pozycje TRUE stosuje [H] w PDF.
#'
#' @return Gotowy ggplot lub numerowane rysunki PDF/HTML.
#'
#' @details
#'   * Jeden rok odpowiada jednej linii w każdym panelu.
#'   * Starsze roczniki są jaśniejsze i bardziej przezroczyste.
#'   * Najnowszy pełny rok jest na wierzchu i ma grubszą linię.
#'   * Kolor danego roku pozostaje taki sam na wszystkich rysunkach.
#'   * Funkcja nie zmienia wartości miesięcznych wpływów.
#'
#' @examples
#' wykres_sezonowosci(sezony, wyroznij_najnowszy_rok = TRUE)

wykres_sezonowosci <- function(
    dane,
    podpis = "Sezonowość miesięcznych wpływów federalnych USA",
    zrodlo = "Opracowanie własne na podstawie danych U.S. Treasury.",
    id_wezlow = NULL,
    kolumny = wyglad$wykres$kolumny,
    wiersze = wyglad$wykres$wiersze,
    skale = "free_y",
    kolory = wyglad$kolory$sezony,
    grubosc_linii = wyglad$wykres$grubosc_linii,
    wyroznij_najnowszy_rok = TRUE,
    mnoznik_grubosci = 1.8,
    przezroczystosc_starszych = 0.65,
    rozmiar_czcionki = 10,
    szerokosc = 7,
    wysokosc = 4.8,
    zatrzymaj_pozycje = TRUE
) {
  # --- 1. Sprawdzenie danych -------------------------------
  wymagane <- c("nr_miesiaca", "rok", "mld_usd", "panel", "id_wezla")
  if (!is.data.frame(dane) || nrow(dane) < 1L ||
      !all(wymagane %in% names(dane))) {
    stop("Niepoprawne dane dla wykresu sezonowości.")
  }
  if (!is.numeric(dane$nr_miesiaca) ||
      !is.numeric(dane$rok) || !is.numeric(dane$mld_usd) ||
      any(!is.finite(dane$nr_miesiaca)) ||
      any(!is.finite(dane$rok)) ||
      any(!is.finite(dane$mld_usd)) ||
      anyNA(dane$panel) || anyNA(dane$id_wezla) ||
      any(!dane$nr_miesiaca %in% 1:12)) {
    stop("Niepoprawne wartości miesięcy, lat lub dochodów.")
  }
  skale <- match.arg(skale, c("free_y", "fixed", "free_x", "free"))
  if (!is.numeric(kolumny) || !is.numeric(wiersze) ||
      length(kolumny) != 1L || length(wiersze) != 1L ||
      any(!is.finite(c(kolumny, wiersze))) ||
      any(c(kolumny, wiersze) < 1) ||
      any(c(kolumny, wiersze) != floor(c(kolumny, wiersze)))) {
    stop("Liczba kolumn i wierszy musi być dodatnia.")
  }
  if (!is.character(kolory) || length(kolory) < 2L || anyNA(kolory)) {
    stop("'kolory' musi zawierać przynajmniej dwa kolory.")
  }
  if (!is.numeric(mnoznik_grubosci) ||
      length(mnoznik_grubosci) != 1L ||
      !is.finite(mnoznik_grubosci) || mnoznik_grubosci < 1) {
    stop("'mnoznik_grubosci' musi być liczbą >= 1.")
  }
  if (!is.numeric(przezroczystosc_starszych) ||
      length(przezroczystosc_starszych) != 1L ||
      !is.finite(przezroczystosc_starszych) ||
      przezroczystosc_starszych <= 0 ||
      przezroczystosc_starszych > 1) {
    stop("'przezroczystosc_starszych' musi należeć do (0, 1].")
  }

  # --- 2. Wybór węzłów i identyfikacja ostatniego roku ------
  if (!is.null(id_wezlow)) {
    dane <- dplyr::filter(dane, id_wezla %in% id_wezlow)
    if (nrow(dane) == 0L) stop("Nie znaleziono wskazanych węzłów.")
  }
  najnowszy_rok <- max(dane$rok)
  nazwy_miesiecy <- c(
    "sty", "lut", "mar", "kwi", "maj", "cze",
    "lip", "sie", "wrz", "paź", "lis", "gru"
  )

  # Gradient skaluje lata jednakowo na wszystkich panelach.
  zakres_lat <- range(dane$rok)
  if (diff(zakres_lat) == 0) zakres_lat <- zakres_lat + c(-0.5, 0.5)
  lata_legendy <- sort(unique(c(min(dane$rok), max(dane$rok))))

  # --- 3. Podział na zestawy paneli ------------------------
  identyfikatory <- sort(unique(dane$id_wezla))
  liczba_paneli <- kolumny * wiersze
  zestawy <- split(
    identyfikatory,
    ceiling(seq_along(identyfikatory) / liczba_paneli)
  )

  # --- 4. Rysowanie linii sezonowych -----------------------
  rysunki <- lapply(zestawy, function(ids) {
    wybrane <- dplyr::filter(dane, id_wezla %in% ids)
    p <- ggplot2::ggplot(
      wybrane,
      ggplot2::aes(
        x = nr_miesiaca, y = mld_usd,
        group = rok, colour = rok
      )
    )

    if (wyroznij_najnowszy_rok) {
      starsze <- dplyr::filter(wybrane, rok != najnowszy_rok)
      najnowsze <- dplyr::filter(wybrane, rok == najnowszy_rok)

      # Tło: lata wcześniejsze, o mniejszej intensywności.
      if (nrow(starsze) > 0L) {
        p <- p + ggplot2::geom_line(
          data = starsze,
          linewidth = grubosc_linii,
          alpha = przezroczystosc_starszych
        )
      }
      # Najnowszy rok: osobna, ostatnia warstwa.
      if (nrow(najnowsze) > 0L) {
        p <- p + ggplot2::geom_line(
          data = najnowsze,
          linewidth = grubosc_linii * mnoznik_grubosci,
          alpha = 1
        )
      }
    } else {
      p <- p + ggplot2::geom_line(linewidth = grubosc_linii)
    }

    # --- 5. Formatowanie miesięcy, gradientu i paneli ------
    p +
      ggplot2::facet_wrap(
        ggplot2::vars(panel), scales = skale, ncol = kolumny,
        labeller = ggplot2::labeller(
          panel = ggplot2::label_wrap_gen(
            width = wyglad$wykres$zawijanie_etykiet
          )
        )
      ) +
      ggplot2::scale_x_continuous(
        breaks = 1:12, labels = nazwy_miesiecy
      ) +
      ggplot2::scale_y_continuous(
        labels = scales::label_number(decimal.mark = ",", big.mark = " ")
      ) +
      ggplot2::scale_colour_gradientn(
        colours = kolory, limits = zakres_lat,
        breaks = lata_legendy,
        labels = scales::label_number(accuracy = 1, big.mark = "")
      ) +
      ggplot2::labs(x = NULL, y = "mld USD", colour = "Rok") +
      motyw_szeregow +
      ggplot2::theme(
        text = ggplot2::element_text(
          size = rozmiar_czcionki, colour = wyglad$kolory$tekst
        ),
        legend.position = "bottom"
      )
  })

  # --- 6. Podpisy, źródła i numeracja ----------------------
  renderuj_rysunki_pracy(
    wykresy = rysunki, podpis = podpis, zrodlo = zrodlo,
    szerokosc = szerokosc, wysokosc = wysokosc,
    zatrzymaj_pozycje = zatrzymaj_pozycje
  )
}

# ===== ORYGINALNY CHUNK: funkcja-wykres-acf (linia 2307) =====

# ============================================================
# FUNKCJA WIZUALIZACYJNA — AUTOKORELACJA ACF
# ============================================================
#
# Funkcja:
# - rysuje współczynniki autokorelacji,
# - wyróżnia opóźnienia sezonowe (12, 24, 36),
# - pokazuje orientacyjne granice 95%,
# - stosuje styl całego raportu,
# - nie przelicza wartości ACF.
#
# Podział na panele określamy osobno, podczas
# wywoływania funkcji.
# ============================================================

#' Wykres funkcji autokorelacji
#'
#' @param dane_acf Ramka zawierająca:
#'   opoznienie, acf, roczne, granica, panel.
#'
#' @return Obiekt ggplot bez narzuconego podziału
#'   na panele.
#'
#' @details
#'   * Zwykłe opóźnienia są szaroniebieskie.
#'   * Opóźnienia sezonowe są turkusowe.
#'   * Linie przerywane odpowiadają granicom 95%.
#'   * Wspólna oś Y obejmuje przedział [-1, 1].
#'   * Funkcja współpracuje z facet_wrap().

wykres_acf <- function(dane_acf) {

  # --- 1. Maksymalne opóźnienie ---------------------------

  lag_max <- max(dane_acf$opoznienie)

  # --- 2. Granice 95% dla poszczególnych paneli -----------

  granice <- dplyr::distinct(
    dane_acf,
    panel,
    granica,
    dplyr::across(
      dplyr::any_of("panel_porownania")
    )
  )

  # --- 3. Konstrukcja wykresu -----------------------------

  ggplot2::ggplot(
    dane_acf,
    ggplot2::aes(
      x = opoznienie,
      y = acf
    )
  ) +

    # Linia pozioma odpowiadająca ACF = 0.
    ggplot2::geom_hline(
      yintercept = 0,
      colour = wyglad$kolory$granica,
      linewidth = 0.3
    ) +

    # Górna granica orientacyjnego przedziału.
    ggplot2::geom_hline(
      data = granice,
      ggplot2::aes(yintercept = granica),
      colour = wyglad$kolory$granica,
      linetype = "dashed",
      linewidth = 0.35
    ) +

    # Dolna granica orientacyjnego przedziału.
    ggplot2::geom_hline(
      data = granice,
      ggplot2::aes(yintercept = -granica),
      colour = wyglad$kolory$granica,
      linetype = "dashed",
      linewidth = 0.35
    ) +

    # Współczynniki ACF.
    # Kolor zależy od tego, czy opóźnienie
    # jest wielokrotnością 12 miesięcy.
    ggplot2::geom_segment(
      ggplot2::aes(
        xend = opoznienie,
        y = 0,
        yend = acf,
        colour = roczne
      ),
      linewidth = wyglad$wykres$grubosc_linii,
      na.rm = TRUE
    ) +

    # Informacja dla szeregu o stałych wartościach,
    # dla którego ACF nie jest określona.
    ggplot2::geom_text(
      data = dplyr::filter(
        dane_acf,
        is.na(acf),
        opoznienie == 1L
      ),
      x = lag_max / 2,
      y = 0.32,
      label = "ACF nieokreślona",
      size = 3
    ) +

    # Kolory zgodne z paletą raportu.
    ggplot2::scale_colour_manual(
      values = c(
        "FALSE" = wyglad$kolory$acf,
        "TRUE" = wyglad$kolory$acf_roczne
      ),
      guide = "none"
    ) +

    # Opóźnienia w miesiącach.
    ggplot2::scale_x_continuous(
      breaks = seq(
        0,
        lag_max,
        by = okres_sezonowy / 2L
      ),
      limits = c(0, lag_max)
    ) +

    # Jednolita skala autokorelacji.
    ggplot2::scale_y_continuous(
      limits = c(-1, 1),
      breaks = seq(-1, 1, by = 0.5)
    ) +

    ggplot2::labs(
      x = "Opóźnienie (miesiące)",
      y = "ACF"
    ) +

    motyw_szeregow
}
