# Naprawa błędu `nie można zmienić wartości zablokowanego połączenia dla params`

## Przyczyna

Poprzednia poprawka usuwała nadpisywanie `params` w `sekcje/*.Rmd` i przy odczycie RDS, ale w `R/00_wspolne.R` pozostawała instrukcja `if (!exists(...)) params <- list(...)`. Przy renderowaniu R Markdown obiekt `params` jest zablokowany; jego ponowne przypisanie może przerwać Knit już w pierwszym chunku.

## Co skopiować do istniejącego projektu

**Minimalna poprawka:** zastąp tylko plik `R/00_wspolne.R` plikiem z tego ZIP-a, zakładając, że wcześniej zastosowano poprawkę `poprawka_params`.

**Jeśli nie masz pewności, która wersja jest na dysku:** podmień katalog `R/` (zachowując własne zmiany w plikach), `sekcje/` oraz `raport_glowny.Rmd`. Nie nadpisuj ani nie usuwaj `DANE/` i `cache/`.

## Sprawdzenie w konsoli RStudio (z katalogu głównego projektu)

```r
getwd()
grep("params\\s*<-", readLines("R/00_wspolne.R"), value = TRUE)
grep("params\\s*<-", readLines("sekcje/01_dane.Rmd"), value = TRUE)
```

Oba wyszukiwania powinny zwrócić `character(0)`.

Najpierw oblicz dane, następnie renderuj (Terminal w RStudio):

```powershell
Rscript uruchom.R oblicz 01
Rscript uruchom.R render 01
```

Przy bezpośrednim Knit w `sekcje/01_dane.Rmd` musi już istnieć `cache/01_dane.rds`.

Jeśli błąd nadal występuje, w konsoli RStudio wykonaj:

```r
normalizePath("sekcje/01_dane.Rmd")
readLines("sekcje/01_dane.Rmd")[30:40]
readLines("R/00_wspolne.R")[1:14]
```

Pozwoli to ustalić, czy RStudio używa aktualnej kopii plików.

**Status:** zweryfikowano strukturę plików i brak przypisania do `params` w kodzie renderowania; nie wykonano pełnego Knit (brak R i danych CSV w środowisku przygotowania).
