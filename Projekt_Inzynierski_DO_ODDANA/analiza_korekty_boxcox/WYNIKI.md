# Wplyw usuniecia korekty przy odwrotnej transformacji Boxa-Coxa

Analize wykonano 18 grudnia 2026 r. na aktualnym kodzie
`Projekt_jednoplikowy/raport_calosc.Rmd` i jego pliku CSV. Skrypt
`porownanie.R` odczytuje i wykonuje oryginalne bloki przygotowania danych
oraz obliczen Boxa-Coxa w osobnym procesie R. Nie edytuje funkcji projektu.
Modele dopasowano ponownie; nie wykorzystano gotowych prognoz z cache.
Sumy MD5 potwierdzaja brak zmian w raporcie, danych i cache
(`kontrola_plikow.csv`).

## Co porownano

W obu wariantach stosowana jest transformacja Boxa-Coxa. Jedyna roznica
w porownywanych prognozach to odwrocenie transformacji:

- aktualnie: `InvBoxCox(pred, lambda, biasadj = TRUE, fvar = v) - przes`;
- alternatywnie: `InvBoxCox(pred, lambda) - przes`.

Oryginalna funkcja juz zapisuje obie wersje, wiec wykorzystano te same
dopasowania, parametry lambda, przesuniecia i horyzonty. Zestawienie obejmuje
ETS i ARIMA, 10 wezlow i po 12 miesiecy w dwoch podzialach: 480 par prognoz.

## Wyniki w sekcji wyboru Boxa-Coxa

Okres oceny: listopad 2024 - pazdziernik 2025. MASE jest usredniony rowno
po 10 szeregach; mniejszy wynik jest lepszy. Ponizsza tabela dotyczy
wszystkich kandydatow z BC, rowniez tych odrzuconych przez wybor skali.

| Model | Sredni MASE z korekta | Sredni MASE bez korekty | Zmiana po usunieciu |
|---|---:|---:|---:|
| ETS | 1.834552 | 1.838807 | +0.23% (gorzej) |
| ARIMA | 1.629235 | 1.584265 | -2.76% (lepiej) |

Korekta podnosila poziom prognoz srednio o 3.94% dla ETS i 4.67% dla ARIMA.
To srednia z 10 wskaznikow: srednia roznica kwot podzielona przez srednia
bezwzgledna prognoze bez korekty w danym szeregu. Nie jest to srednia
procentowych bledow ani spadek procentowy po usunieciu korekty.

Wplyw roznil sie miedzy szeregami. Dla Pozostalych dochodow wynosil
11.33% (ETS) i 14.44% (ARIMA), a dla Ubezpieczen i emerytur ok. 0.27-0.28%.
Przyklady zmian MAE po usunieciu korekty:

- ARIMA, Grupa 1: spadek o 19.17%;
- ARIMA, Podatki od osob fizycznych: spadek o 18.89%;
- ETS, Podatki od osob fizycznych: wzrost o 13.32%;
- ETS, Ogolem: wzrost o 9.91%.

Zmiana wplywa na wybor skali wedlug oryginalnej zasady scislej poprawy MASE:
7 z 20 par wezel-model zmieniloby decyzje. Szczegoly:

- ETS, Akcyza: BC -> bez BC;
- ETS i ARIMA, Cla: BC -> bez BC;
- ARIMA, Podatki od osob fizycznych: bez BC -> BC;
- ETS i ARIMA, Podatki od spadkow i darowizn: bez BC -> BC;
- ETS, Pozostale dochody: bez BC -> BC.

Czesc decyzji jest bliska remisu; sama liczba zmian nie opisuje ich wielkosci.

## Dodatkowa ocena na koncowych 12 miesiacach

Okres: listopad 2025 - pazdziernik 2026. Te dane nie byly uzywane do wyboru
korekty ani zmiany kodu. Przy porownaniu wszystkich kandydatow z BC:

| Model | Sredni MASE z korekta | Sredni MASE bez korekty | Zmiana po usunieciu |
|---|---:|---:|---:|
| ETS | 1.522612 | 1.456434 | -4.35% |
| ARIMA | 1.986616 | 1.842018 | -7.28% |

Dla ETS srednia po szeregach wartosc RMSE jednak rosnie z 18.81 do 19.38
mld USD, mimo poprawy sredniego MASE. Dla ARIMA spada z 17.80 do 16.81.
Wniosek zalezy wiec od metryki oraz szeregu.

Po zachowaniu oryginalnych decyzji o skali (6 wezlow z BC w ETS i 5 w ARIMA)
i usunieciu korekty tylko z wybranych prognoz BC, sredni MASE wszystkich
10 wezlow wynosi odpowiednio 1.490213 -> 1.440023 dla ETS oraz
2.003982 -> 1.877709 dla ARIMA. Nie sa to wyniki po uzgadnianiu.

## Interpretacja

Korekta jest stosowana, poniewaz odwrotna transformacja jest nieliniowa.
Jej zadaniem jest przyblizenie sredniej na oryginalnej skali. Zwykle
odwrocenie transformacji przy normalnym rozkladzie na skali przeksztalconej
daje mediane. Nie oznacza to, ze korekta musi poprawiac empiryczne MAE,
MASE czy RMSE. MAE i MASE preferuja mediane jako prognoze punktowa.

Usuniecie korekty jest mozliwym wyborem metodologicznym, ale zmienia
prognozowana charakterystyke rozkladu i czesc wnioskow sekcji Boxa-Coxa.
Obecna analiza nie uzasadnia automatycznego wyboru jednego wariantu dla
wszystkich szeregow.

Nie przeliczano uzgadniania, reszt bez korekty ani pelnej walidacji rolling-origin.
Nie badano istotnosci statystycznej roznic. Nie nalezy rozszerzac wynikow
na caly pipeline bez dodatkowego przeliczenia.

## Uzupelnienie: wplyw na wnioski o modelach bazowych

Skrypt `ocena_wnioskow.R` uwzglednia ponowny wybor skali na wewnetrznej
ocenie po usunieciu korekty. To istotnie inny eksperyment niz samo usuniecie
korekty z juz wybranych prognoz. Decyzje sa podejmowane wylacznie na
wewnetrznym oknie XI 2024 - X 2025, a efekty ocenione na XI 2025 - X 2026.

| Usrednianie MASE | ETS aktualnie | ETS bez korekty i z ponownym wyborem skali | SNaive (bez zmian) |
|---|---:|---:|---:|
| Rowne wagi wezlow | 1.490213 | 1.713810 | 1.726935 |
| Rowne wagi poziomow | 1.154126 | 1.257900 | 1.225608 |

W pierwszym zestawieniu ETS pozostaje liderem wsrod czterech modeli
bazowych, lecz jego przewaga nad SNaive maleje z ok. 13.7% do ok. 0.76%.
W drugim zestawieniu lider zmienia sie z ETS na SNaive.
ARIMA przy ponownym wyborze skali ma MASE 2.005375 po wezlach
(aktualnie 2.003982) i 1.312333 po poziomach (aktualnie 1.332144).
Naive i SNaive nie stosuja tej transformacji i pozostaja bez zmian.

Wyniki aktualne dla ETS i ARIMA z odtworzenia biezacego kodu zgadzaja sie
z oryginalnym cache modulu 04. Wyniki Naive i SNaive odczytano z tego cache.
Pelna tabela znajduje sie w `wplyw_na_modele_bazowe.csv`.

Zatem ogolne wnioski o koniecznosci oceny modeli i zaleznosci skutecznosci
od okresu pozostaja uzasadnione, ale wniosek o przewadze ETS staje sie
slabszy i zalezy od sposobu usredniania. Konkretnych zwyciezcow metod
uzgadniania i rolling-origin po zmianie nadal nie ustalono. Korekta wplywa
na prognozy, wybor skali, reszty uzywane przez WLS/MinT oraz dobor rodziny
w MIX. Obecne rankingi metod uzgadniania nie moga byc automatycznie
przeniesione na wariant bez korekty.

## Pliki i odtworzenie

- `porownanie.R`: skrypt odczytujacy aktualny kod bez jego edycji;
- `podsumowanie.csv`: srednie wyniki dla obu okresow;
- `porownanie_szeregow.csv`: 40 porownan wezel-model-okres;
- `prognozy_szczegolowe.csv`: 480 par prognoz miesiecznych;
- `wybor_transformacji.csv`: miary i decyzje z korekta i bez niej;
- `walidacja_przy_stalym_wyborze*.csv`: efekt przy oryginalnym wyborze skali;
- `kontrola_plikow.csv`: sumy kontrolne przed i po analizie;
- `sesja_R.txt`: wersje R i pakietow;
- `przebieg.txt`: zapis przebiegu obliczen.

Uruchomienie z katalogu glownego repozytorium:

```powershell
& 'C:/Program Files/R/R-4.5.1/bin/Rscript.exe' --vanilla analiza_korekty_boxcox/porownanie.R
```
