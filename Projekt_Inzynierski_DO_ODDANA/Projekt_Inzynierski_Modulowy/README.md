# Projekt inżynierski — wersja modułowa (R + RDS)

**Źródło:** `referencja/raport_oryginalny.Rmd`, niezmieniona kopia pełnej wersji.
**Cel migracji:** ta sama metodologia i te same obliczenia, ale bez ponownego dopasowywania modeli podczas edycji wykresów, tekstu lub tabel.

## 1. Co znajduje się w projekcie

| Etap | Obliczenia | Renderowanie | Wynik cache | Zakres |
|---|---|---|---|---|
| 00_wstep | — | `sekcje/00_wstep.Rmd` | — | Wprowadzenie, cele, pytania badawcze i zakres pracy |
| 01_dane | `obliczenia/01_dane.R` | `sekcje/01_dane.Rmd` | `cache/01_dane.rds` | Import, kontrola kompletności, hierarchia, podział trening/walidacja |
| 02_eda | `obliczenia/02_eda.R` | `sekcje/02_eda.Rmd` | `cache/02_eda.rds` | Struktura dochodów i pełna hierarchia; pary wykresów historii i sezonowości dla 7 wybranych szeregów, interpretacje |
| 03_boxcox | `obliczenia/03_boxcox.R` | `sekcje/03_boxcox.Rmd` | `cache/03_boxcox.rds` | Wybór skali dla ETS i ARIMA według MASE i prognozy mieszane |
| 04_prognozy_bazowe | `obliczenia/04_prognozy_bazowe.R` | `sekcje/04_prognozy_bazowe.Rmd` | `cache/04_prognozy_bazowe.rds` | Naive, SNaive, ETS, ARIMA – modele i ocena |
| 05_uzgadnianie | `obliczenia/05_uzgadnianie.R` | `sekcje/05_uzgadnianie.Rmd` | `cache/05_uzgadnianie.rds` | BU, TD, MO, OLS, WLS, MinT, MIX |
| 07_rolling_origin | `obliczenia/07_rolling_origin.R` | `sekcje/07_rolling_origin.Rmd` | `cache/07_rolling_origin.rds` | Expanding-window rolling-origin, H=3/6/12 i MIX |

Dodatkowo:
- `R/00_wspolne.R` — pakiety, kolory i funkcje tabel oraz wykresów używane w raporcie.
- `R/parametry.R` — **jedno źródło konfiguracji**: ścieżka CSV, źródło, nazwa sumy i horyzont walidacji.
- `R/01_cache.R` — weryfikacja podpisu wejść, odczyt/zapis RDS i kolejność etapów (małe pliki `*.meta.rds` do kontroli aktualności).
- `R/02_testy.R` — podstawowe kontrole wyników (uruchamiane w R).
- `R/testy_refaktoryzacji.R` — zgodność danych, wykresów, tabel, wag i prognoz po uproszczeniu kodu.
- `fragmenty/*.Rmd` — oryginalne sekcje opisowe, wykresy i tabele. **Nie dopasowują modeli.**
- `raport_glowny.Rmd` — jedna całość, korzystająca z cache każdej sekcji.
- `uruchom.R` — jeden punkt uruchomieniowy.
- `referencja/` — oryginalny plik raportu i dotychczasowe README (bez utraty archiwum).
- `referencja/05_prognozy_boxcox.R` — dawny, nieużywany etap prognoz na skali BC; aktywny wybór skali i prognozowanie znajdują się w module 03.
- `MAPA_CHUNKOW.json` — każdy chunk z pełnego raportu, jego miejsce w projekcie i numer oryginalnej linii.

## 2. Pierwsze uruchomienie na Windows / RStudio

1. Rozpakuj cały ZIP do **jednego katalogu** (nie otwieraj modułów bez rozpakowania).
2. Otwórz `Projekt_Inzynierski.Rproj` w RStudio.
3. Dane są w `DANE/DANE_FINANSOWE.csv`. Inną ścieżkę można ustawić w `R/parametry.R`.
4. Zainstaluj potrzebne pakiety: `Rscript instaluj_pakiety.R`. Do PDF dodatkowo potrzebujesz XeLaTeX i czcionki EB Garamond.
5. Otwórz Terminal w RStudio i wykonaj:

```powershell
Rscript uruchom.R oblicz 01
Rscript uruchom.R render 01
```

6. Po potwierdzeniu pierwszej sekcji uruchom pozostałe obliczenia:

```powershell
Rscript uruchom.R oblicz wszystkie
Rscript uruchom.R testy
Rscript uruchom.R raport
```

7. Gotowy PDF znajduje się w `wyniki/`. Jeśli rendering nie działa, zobacz sekcję „Wymagania i ograniczenia”.

Natywnie w konsoli R zamiast Terminala możesz użyć `system('Rscript uruchom.R oblicz 01')` lub wywołać `source('R/01_cache.R'); projekt_oblicz_etap('01_dane')`.

## 3. Codzienne szybkie zmiany

**Edytujesz wstęp:** treść znajduje się w `fragmenty/00_wstep.Rmd`.
Samodzielny dokument `sekcje/00_wstep.Rmd` można uruchomić przez Knit lub:

```powershell
Rscript uruchom.R render 00
```

Wstęp nie wymaga danych ani cache. Jest dołączany przed rozdziałem o danych
w `raport_glowny.Rmd` oraz uwzględniany przez `render wszystkie`.

**Zmieniasz tylko wygląd tabeli / wykresu / tekst w sekcji 05:**

```powershell
Rscript uruchom.R render 05
```

Po zmianach obliczenia nie będą ponowione, o ile podpis źródeł i obliczeń pozostał niezmieniony. Runner najpierw odczytuje małe `*.meta.rds`, a właściwy duży RDS otwiera dopiero podczas renderowania.

**Zmieniasz sposób estymacji w 05:**

```powershell
Rscript uruchom.R oblicz 05
Rscript uruchom.R render 05
```

Zmiana etapu 05 unieważnia cache rolling-origin w etapie 07.

**Zmieniasz horyzont lub plik danych:** zrób to w `R/parametry.R` i uruchom odpowiednie obliczenia ponownie. Edytowanie samego YAML w `.Rmd` nie zmienia wyników cache.

**Zmieniasz kolory lub wspólny renderer w `R/00_wspolne.R`:** obecna kontrola podpisu ostrożnie unieważni także cache etapów. Aby tego uniknąć, trzymaj wyłącznie kosmetyczne zmiany w `fragmenty/*.Rmd` lub rozdziel osobno wspólny kod prezentacji i obliczeń przy kolejnej refaktoryzacji.

**Sprawdzasz status bez liczenia:**

```powershell
Rscript uruchom.R status
```

**Zmniejszenie kosztu rolling-origin:** w `obliczenia/07_rolling_origin.R` oryginalny chunk `rolling-konfiguracja` ma `oblicz_mix = TRUE`. Na pierwszy test możesz ustawić `FALSE` (to zmienia eksperyment!), następnie przywrócić `TRUE`. Oddzielne RDS-y dla punktów startowych są w `cache/rolling/`; przy przerwaniu uruchomienie wznawia brakujące punkty.

## 4. Umowa danych: co tworzy każdy moduł

### 01 — Dane i hierarchia
Wejście: `DANE/DANE_FINANSOWE.csv`, stała `mapa_grup`, parametry w `R/parametry.R`.
Wyjście: `dane_ts`, `skladniki`, `wezly`, `trening`, `walidacja`, `daty_trening`, `daty_walidacji`, `z_panelami`, `motyw_szeregow`, wskaźniki zbioru.
Kontrola: 10 węzłów, 7 kategorii, brak braków wejściowych, wspólne daty, sumowanie hierarchii.

### 02 — EDA
Wejście: wynik etapu 01.
Wyjście: `historia`, `pelne_lata`, `udzialy`, `sezony`, `wezly_schemat`, `grupy_schemat` i udziały grup.
Kontrola: tylko pełne lata w odpowiednich analizach, właściwe jednostki i okres treningowy.

### 03 — Box-Cox
Uruchom `Rscript uruchom.R render 03` z katalogu projektu. Polecenie przelicza potrzebne etapy i zapisuje PDF w `wyniki/03_boxcox.pdf`. Git śledzi kopię w `sekcje/03_boxcox.pdf`. Po kompilacji odtwórz ją w PowerShell poleceniem `Copy-Item -LiteralPath wyniki/03_boxcox.pdf -Destination sekcje/03_boxcox.pdf -Force`.

Na ostatnich 12 miesiącach treningu porównujemy MASE bez transformacji i z transformacją. Na wcześniejszych danych dobieramy przesunięcie do minimum 0,5 mld USD i parametr λ z przedziału [0, 1] metodą Guerrero. Na obu skalach pakiet `forecast` dobiera modele osobno przez `ets(additive.only = TRUE)` i `auto.arima(seasonal = TRUE, stepwise = TRUE, approximation = FALSE)`. Przy remisie pozostaje skala pierwotna.

Po wyborze skali ponownie dopasowujemy modele na pełnym treningu. W `cache/03_boxcox.rds` zapisujemy m.in. `bc_decyzje`, `bc_prognozy_finalne`, oba warianty skali w `bc_kandydaci` i ich reszty treningowe w `bc_reszty_kandydatow`.

### 04 — Modele bazowe
`Rscript uruchom.R render 04` ocenia `bc_prognozy_finalne` na końcowym oknie walidacji. ETS i ARIMA przejmują wybory skali z etapu 03. Wyniki to `prognozy_bazowe`, `bledy_bazowe` oraz `srednie_bazowe` z równymi wagami węzłów i z równymi wagami poziomów.

### 05 — Uzgadnianie
`Rscript uruchom.R render 05` przedstawia BU, TD-H, TD-P, MO-H, MO-P, OLS, WLS (wariancje reszt), MinT i MinT Shrink dla czterech prognoz bazowych z etapu 04. Warianty H wykorzystują sumy treningowe, warianty P wykorzystują proporcje prognoz z danego miesiąca. Kontrole obejmują addytywność, zachowanie prognoz na poziomie wyjściowym i zgodność wyników BASE z etapem 04. `porownania_05` rozróżnia niezmienione prognozy i remisy MASE, a `miesieczne_zmiany_05` przechowuje składniki zmiany MASE. Średnie dla całej hierarchii są w `srednie_05`, a średnie poszczególnych poziomów w `poziomy_05`.

Obliczenia zachowują również warianty pomocnicze ETS_BC, ARIMA_BC, MIX i WLS-Struct. Wariant MIX wybiera najniższe RMSE spośród sześciu kandydatów z okna wewnętrznego etapu 03. W porównaniach szczegółowych pomijamy prognozy identyczne z bazą. Raport nie zawiera odrębnego rozdziału prognoz Boxa-Coxa, ponieważ wybór skali i przygotowanie prognoz należą do etapu 03.

PDF-y powstają w `wyniki/`. Po kompilacji odtwórz kopię, którą śledzi Git w `sekcje/`, zgodnie z przykładem dla modułu 03.

### 07 — Rolling-origin
Wejście: wcześniejsze dane i funkcje uzgadniania.
Wyjście: `rolling_wyniki_okien`, `rolling_prognozy`, `rolling_podsumowanie`, `rolling_wybory_skali`, `rolling_diagnostyka`, pliki `cache/rolling/origin_*.rds`.
Kontrola: okno początkowe 72, krok 3, H=3/6/12; brak podglądu przyszłości w oknach i przeliczenie parametrów w każdym oknie.

Rolling-origin porównuje Naive, SNaive, ETS, ARIMA i opcjonalnie MIX. W każdym lokalnym treningu ETS i ARIMA wybierają skalę na jego ostatnich 12 miesiącach według MASE (BC tylko przy ścisłej poprawie), po czym są dopasowywane ponownie na całym lokalnym treningu. Wykorzystują funkcje `bc_przygotuj()` i `bc_prognozuj()` z modułu 03, w tym lambda [0, 1], addytywne ETS, ustawienia ARIMA i korektę średniej. Prognozy i reszty do uzgadniania pochodzą z tego samego wybranego wariantu. ETS_BC i ARIMA_BC nie są osobnymi rodzinami w wynikach rolling-origin.

MIX wybiera jedną z czterech metod według RMSE na wewnętrznych 12 miesiącach; dopasowanie ETS i ARIMA do tej oceny obejmuje dodatkowy, wcześniejszy wybór skali. `rolling_wybory_skali` przechowuje decyzje dla pełnych lokalnych treningów. Zmiana kodu unieważnia dotychczasowe podpisy okien; uruchom `Rscript uruchom.R render 07`, aby przeliczyć wyniki i wygenerować aktualny PDF.

`Rscript R/testy_rolling_origin.R` sprawdza zgodność z wynikami modułu 03 na identycznym treningu, niezmienność po usunięciu przyszłych obserwacji oraz zgodność skali prognoz i reszt. Wymaga aktualnego cache etapu 07.

Rozdział `fragmenty/07_rolling_origin.Rmd` prezentuje kolejno: modele bazowe,
Boxa–Coxa, uzgadnianie, horyzonty, poziomy hierarchii, porównanie z końcowym
podziałem oraz wnioski. Schemat pierwszych i ostatnich trzech iteracji korzysta
z zapisanych `rolling_ustawienia`, `rolling_punkty` i dat podziału, bez osobnej
tabeli parametrów. Pomocniki prezentacji są w `R/07_rolling_prezentacja.R`;
nie zmieniają podpisów cache ani metodologii obliczeń.

Prezentacja obejmuje pełny zestaw zapisanych uzgodnień: BU, TD-H, TD-P,
MO-H, MO-P, OLS, WLS-Var, WLS-Struct, MinT-Sample i MinT-Shrink oraz BASE.
Ten sam zestaw służy do wyboru liderów w rolling-origin i końcowym teście.
MinT-Sample odpowiada metodzie MinT, a WLS-Var metodzie WLS z rozdziału 05.

Wyniki ETS i ARIMA obejmują lokalny wybór skali. Zewnętrznych prognoz obu
skal nie zapisano, więc analizę ETS/ETS_BC i ARIMA/ARIMA_BC można przeprowadzić
tylko na wewnętrznych MASE z `rolling_wybory_skali`. Nie można z nich wyznaczyć
zewnętrznych korzyści BC dla H=3/6/12 ani ich RMSSE. MIX w etapach 05 i 07 ma
inny zestaw kandydatów; rozdział zaznacza tę różnicę. Dodatkowe oceny H=3/6
końcowego testu agregują już zapisane prognozy etapu 05.

Sprawdzenie nowych agregacji bez estymacji modeli:

```r
source("R/testy_prezentacji_rolling.R")
```

Kompilacja wyłącznie z gotowych RDS (z konsoli R w katalogu projektu):

```r
rmarkdown::render("sekcje/07_rolling_origin.Rmd", output_dir = "wyniki")
rmarkdown::render("raport_glowny.Rmd", output_dir = "wyniki")
```

W przeciwieństwie do runnera `uruchom.R render/raport`, powyższe wywołania
nie uruchamiają kontroli podpisów z automatycznym przeliczaniem etapów.
Wymagają istniejących, zgodnych wyników. Po renderowaniu należy odtworzyć
śledzoną kopię modułu 07 w `sekcje/`, zgodnie z instrukcją dla modułu 03.

Każdy etap zapisuje **pełny stan R** po wykonaniu obliczeń w `cache/XX_nazwa.rds`, dzięki czemu kolejny etap otrzymuje wszystkie obiekty, typy `tsibble` i modele, a nie tylko tekstowe kolumny. Cena tego uproszczenia: kolejne pliki RDS mogą zawierać wspólne dane i zajmować więcej miejsca. W przyszłości można przejść na węższe kontrakty obiektów.

## 5. Jak dodać nowy moduł

1. Nazwij go `08_nazwa` i wskaż **wejścia i wyjścia** (obiekty R).
2. Utwórz `obliczenia/08_nazwa.R`: obliczenia i funkcje, bez rysunków i tabel.
3. Utwórz `fragmenty/08_nazwa.Rmd`: wyłącznie Markdown, tabele i wykresy. Na początku umieść chunk `projekt_wczytaj_etap('08_nazwa', envir=knitr::knit_global())`.
4. Utwórz `sekcje/08_nazwa.Rmd`, analogicznie do istniejących plików, zawierający YAML, inicjalizację i chunk `child`.
5. Dodaj nazwę do `projekt_etapy` w `R/01_cache.R`; dopisz opis do README i analogiczny chunk do `raport_glowny.Rmd`. Numerację w `uruchom.R` wykrywa się dynamicznie z listy etapów.
6. Rozszerz `R/02_testy.R` o konkretne warunki spójności.
7. Uruchom obliczenia modułu, renderuj tylko jego fragment, a następnie pełny raport.

**Uwaga:** kolejność w `projekt_etapy` jest kolejnością zależności. Jeśli nowy moduł jest niezależny od poprzednich, obecny runner wymaga dostosowania do grafu zależności zamiast prostej listy.

## 6. Jak aktualizować bez uszkadzania wyników

- Zachowaj `referencja/raport_oryginalny.Rmd` jako punkt odniesienia.
- Nowe definicje funkcji pisz w odpowiednich skryptach `obliczenia/`, a nie w raportach.
- Nie edytuj plików `.rds` ręcznie.
- Dane CSV i pliki `.Rds` są wejściami/wyjściami; raporty `.Rmd` nie powinny zmieniać tych plików.
- Przy zmianie kodu obliczeniowego runner sprawdza podpis plików źródłowych i poprzedniego cache.
- Wykresy i tabele dopasowuj do `wyglad`, `motyw_szeregow`, `tabela_praca()` i `renderuj_rysunki_pracy()`.
- Trzymaj końcową walidację poza estymacją Boxa-Coxa, MIX i macierzy wag.
- Dla MinT weryfikuj jednostki reszt; nie sumuj prognoz w skali Boxa-Coxa.
- Nie wpisuj liczb wynikowych ręcznie, jeżeli można je policzyć z obiektów.
- Po przeniesieniu wymagane są **testy równoważności** starego i nowego raportu: prognozy, miary, hierarchia, kolejność węzłów i zakres dat.

## 7. Wymagania i ograniczenia

Pakiety R (co najmniej): `rmarkdown`, `knitr`, `dplyr`, `tidyr`, `tibble`, `readr`, `ggplot2`, `patchwork`, `tsibble`, `fable`, `fabletools`, `feasts`, `corpcor`, `stringr`, `scales`, `kableExtra`, `grid`.
Do PDF: instalacja LaTeX obsługująca XeLaTeX i font **EB Garamond**. Na Windows sprawdź, czy font jest zainstalowany.

**WERYFIKACJA:** struktura źródłowego Rmd i przeniesionych chunków została skontrolowana automatycznie w Pythonie. W tej sesji nie ma `Rscript`, a źródłowy CSV nie został przesłany: nie udało się wykonać estymacji modeli, testów uruchomieniowych ani Knit PDF.

Powyższa uwaga opisuje stan podczas pierwotnej migracji. **Weryfikacja
2026-12-16:** w R 4.5.1 skompilowano zmieniony moduł 07 i pełny raport
z istniejących RDS oraz uruchomiono `R/testy_prezentacji_rolling.R`.
Sprawdzono zgodność agregacji MASE/RMSSE, zmiany względem BASE, odtworzenie
oceny końcowego testu, chronologię i schemat. Nie ponawiano estymacji modeli.

**Ważne:** przeniesiono obecny kod bez zmiany metodologii. Zidentyfikowane wcześniej rozbieżności (np. `cov(E)` vs. `crossprod(E)/nrow(E)` oraz specyfika `corpcor::cov.shrink`) nie zostały w tym zadaniu poprawione, aby migracja nie mieszała refaktoryzacji architektonicznej z poprawkami statystycznymi. Zaznacz je w pracy, a ewentualne poprawki wdrażaj w oddzielnym eksperymencie z porównaniem wyników.

**Ostrzeżenie o renderowaniu:** `raport_glowny.Rmd` używa `child` i wczytuje kolejno gotowe RDS. Jeżeli usuniesz lub zmienisz samodzielnie nazwy fragmentów, master może wymagać aktualizacji.

## 8. Szybka lista komend

```powershell
Rscript uruchom.R status
Rscript uruchom.R oblicz 01
Rscript uruchom.R oblicz wszystkie
Rscript uruchom.R render 03
Rscript uruchom.R render 05
Rscript uruchom.R render wszystkie
Rscript uruchom.R raport
Rscript uruchom.R testy
```

W Windows można alternatywnie użyć `uruchom_windows.bat oblicz 01`. Samodzielny przycisk **Knit** również odczytuje cache, ale nie sprawdza aktualności poprzednich etapów; do pracy produkcyjnej używaj polecenia `Rscript uruchom.R render 0X`.


## Poprawka 2026-11-22 — `params` podczas Knit

W sekcjach i `raport_glowny.Rmd` usunięto przypisanie `params <- dget(...)`,
ponieważ R Markdown tworzy ten obiekt z YAML i blokuje możliwość nadpisania.
W `R/01_cache.R` funkcja `projekt_wczytaj_etap()` pomija `params` odczytany
ze starszych RDS, a nowe cache nie zapisują kopii `params`.
Obliczenia uruchamiane przez `uruchom.R` nadal pobierają parametry
z `R/parametry.R`. Po tej poprawce ponowne obliczanie już istniejących RDS
**nie jest konieczne** wyłącznie z powodu błędu blokady `params`.

Zmiany w konfiguracji parametrów, w szczególności `h_walidacji`, należy
wprowadzać spójnie w `R/parametry.R` oraz w domyślnych wartościach YAML
sekcji i raportu głównego. Ta poprawka nie zmienia metod statystycznych.

Test strukturalny wykonano bez środowiska R. Pierwszy Knit należy sprawdzić
w RStudio z danymi źródłowymi; nie deklarujemy pomyślnego renderowania PDF.


## Poprawka params v2 (2026-11-22)

Usunięto również awaryjne przypisanie `params <- ...` z `R/00_wspolne.R`. Szczegóły i testy: `POPRAWKA_PARAMS_V2.md`.


## Aktualizacja 2026-11-22 – inicjalizacja `params` (v3)

Wszystkie samodzielne dokumenty `.Rmd` odczytują `params` wyłącznie z `R/parametry.R` w chunku inicjalizacyjnym. W YAML nie deklarujemy `params:`. Zob. `POPRAWKA_PARAMS_V3.md`.

## Uproszczenie kodu (2026-12-16)

Funkcje prezentacji obsługują warianty wykorzystywane w obecnych sekcjach.
Funkcje historii i sezonowości zwracają pojedyncze obiekty ggplot, które
`para_wykresow_eda()` łączy i osadza w raporcie. Usunięto nieużywane opcje
wykresu kołowego, dawną diagnostykę ACF/Boxa-Coxa, pomocnicze tabele i wykresy
oraz podsumowania rolling-origin dla pojedynczego kroku H. Ocena pierwszych
H miesięcy, modele, transformacje, uzgodnienia i ich ustawienia pozostają te same.

Starsze RDS nadal można odczytać. Odczyt przywraca dane i aktualne definicje
funkcji ze źródeł; nowy zapis RDS nie przechowuje już kopii funkcji.
Zmiana źródeł unieważnia dotychczasowe podpisy cache zgodnie z mechanizmem
runnera. Refaktoryzacja nie nadpisuje istniejących wyników.

Porównanie z wynikami i funkcjami ze starego cache:

```powershell
Rscript R/testy_refaktoryzacji.R
Rscript R/testy_refaktoryzacji.R --modele
```

Druga komenda dodatkowo dopasowuje modele końcowego testu i pierwszego okna
rolling-origin, porównując wyniki z cache bez jego zapisywania. Opcjonalny
pierwszy argument to katalog kopii źródeł sprzed zmian. Po zapisaniu cache
nową wersją kodu taka kopia jest potrzebna do porównania ze starymi funkcjami.
Kontrole obejmują
15 wykresów, tabele HTML/LaTeX, import, podział danych, wszystkie uzgodnienia
końcowego testu oraz Boxa-Coxa i mianowniki we wszystkich długościach okien.

Raport pokazuje pary wykresów przebiegu i sezonowości dla dochodów ogółem,
obu grup, podatków od osób fizycznych, ubezpieczeń i emerytur, podatków od
przedsiębiorstw oraz ceł. Akcyza, podatki od spadków i darowizn oraz pozostałe
dochody pozostają w danych, schemacie hierarchii i wszystkich eksperymentach.
Starsze RDS nadal zawierają ACF i porównania pierwszych różnic; aktualny
moduł EDA ich nie oblicza. Układ par korzysta z funkcji zwracających wykresy
ggplot oraz pakietu `patchwork`, zachowując dotychczasowe dane i wygląd.

Kolory wykresów są zdefiniowane w `ustawienia_wygladu()` w `R/00_wspolne.R`.
Poprawę błędu oznacza zieleń, pogorszenie ceglasty, a brak zmiany biel.
Porównania Boxa-Coxa używają tych samych barw wariantów dla ETS i ARIMA.
Odczyt cache odświeża paletę ze źródeł bez zmiany zapisanych wyników.

Wspólny skład raportu i samodzielnych sekcji definiuje `R/typografia.tex`:
akapity bez wcięć, stałe odstępy, ochrona nagłówków i pojedynczych wierszy
na granicach stron. Filtr Pandoca `R/typografia.lua` wiąże jednoliterowe
wyrazy z następnym słowem oraz wybrane liczby z jednostkami. Oba pliki
są dołączane w YAML dokumentów; nie uczestniczą w obliczeniach modeli.
