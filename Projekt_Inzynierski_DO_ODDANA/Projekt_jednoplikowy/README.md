# Samodzielna wersja projektu inżynierskiego

Plik `raport_calosc.Rmd` zawiera cały kod obliczeń, tekst wszystkich sekcji,
tabele, wykresy, paletę, ustawienia składu oraz automatyczne odwołania.
Dane źródłowe są w `DANE/DANE_FINANSOWE.csv`. Przenoś oba elementy razem.
Dokument nie korzysta z wersji modułowej, jej plików R ani gotowych wyników RDS.
Każde generowanie ponownie dopasowuje modele, w tym 15 okien rolling-origin
z zagnieżdżonym wyborem MIX. Pełne generowanie może trwać kilkadziesiąt minut;
blok `obliczenia-07-rolling-origin` jest najdłuższym etapem.
Kod pozostaje w źródle; PDF prezentuje sam raport.

## Uruchomienie

Potrzebne są R (sprawdzono na 4.5.1), Pandoc, XeLaTeX i czcionka EB Garamond.
RStudio dostarcza Pandoc. Pakiety R można zainstalować jednorazowo:

```r
install.packages(c("rmarkdown", "knitr", "kableExtra", "dplyr", "tidyr", "tibble",
  "readr", "ggplot2", "patchwork", "tsibble", "fable", "fabletools", "forecast",
  "corpcor", "stringr", "scales"))
```

Otwórz `raport_calosc.Rmd` w RStudio i wybierz **Knit**, albo w katalogu
pakietu wykonaj:

```r
rmarkdown::render("raport_calosc.Rmd", encoding = "UTF-8")
```

Powstanie `raport_calosc.pdf`. Katalog `raport_calosc_files` jest tworzony
automatycznie i zawiera rysunki oraz filtr typografii osadzony w Rmd.
Jego pliki nie są danymi wejściowymi. Przy kolejnym pełnym generowaniu
zostaną odtworzone. Ustawienia modeli i parametry walidacji zachowano
z wersji modułowej.

## Weryfikacja tej wersji

Dokument uruchomiono od początku w osobnym katalogu zawierającym tylko
Rmd i CSV. Porównano 22 zestawy wyników (w tym wszystkie prognozy i błędy
rolling-origin) z wersją modułową, z tolerancją 1e-10. Sprawdzono także
21 tabel, 26 rysunków, 40 odwołań do tabel i treść całego PDF-u.
