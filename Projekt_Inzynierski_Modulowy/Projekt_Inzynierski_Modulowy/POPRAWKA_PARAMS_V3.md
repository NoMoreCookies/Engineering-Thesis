# Poprawka v3: błąd „nie można zmienić wartości zablokowanego połączenia dla params”

## Przyczyna

W sekcjach R Markdown występowała deklaracja `params:` w YAML, a równocześnie modułowa
architektura korzysta z osobnego pliku `R/parametry.R`. Parametry YAML są automatycznie
tworzone jako zablokowany obiekt `params`. Jeśli którykolwiek współdzielony plik podczas
`source()` próbował go przypisać, Knit kończył się błędem w pierwszym chunku.

## Poprawka

- Z `sekcje/01...07_*.Rmd` i `raport_glowny.Rmd` usunięto sekcję `params:` w YAML.
- Każdy plik w chunku inicjalizacyjnym wykonuje `params <- dget(file.path(root, "R", "parametry.R"))`.
- Parametry są zdefiniowane w jednym miejscu (`R/parametry.R`); nie zmienia się ich w YAML.
- `R/00_wspolne.R` nie przypisuje do `params`, a wczytanie RDS nie nadpisuje `params`.

## Jak zastosować poprawkę w istniejącym projekcie

1. Zamknij otwarte pliki `.Rmd` w RStudio, żeby nie zapisać później ich starej wersji.
2. Skopiuj z ZIP-a folder `sekcje/` oraz `raport_glowny.Rmd`. Zaktualizuj też pliki
   `R/00_wspolne.R`, `R/01_cache.R` jeśli nie pochodzą z poprzedniej poprawki.
3. **Nie zastępuj** własnego katalogu `DANE/`, `cache/` ani zmodyfikowanego `R/parametry.R`.
4. Ponownie otwórz `sekcje/01_dane.Rmd` i sprawdź, że w YAML **nie ma `params:`**.
5. W katalogu głównym projektu uruchom `Rscript uruchom.R render 01`.
   To obliczy brakujący RDS przed Knit; sam przycisk Knit wymaga już istniejącego cache.

## Szybki test z konsoli RStudio (katalog główny projektu)

```r
readLines("sekcje/01_dane.Rmd")[1:45]
grep("^params:", readLines("sekcje/01_dane.Rmd"), value = TRUE)
grep("params <- dget", readLines("sekcje/01_dane.Rmd"), value = TRUE, fixed = TRUE)
```

Druga komenda powinna zwrócić `character(0)`, a trzecia jedną linię.

## Zakres i weryfikacja

Poprawka dotyczy tylko inicjalizacji dokumentów, bez zmian modeli i wyników.
Sprawdzono statycznie wszystkie osiem plików R Markdown, zgodność składni bloków YAML,
obecność odczytu centralnej konfiguracji oraz integralność ZIP-a. Nie wykonano
Knit/testu numerycznego — w środowisku przygotowania nie było R.
