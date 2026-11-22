# Centralne parametry projektu. Zmiana pliku unieważnia zależne cache RDS.
# Nie zmieniaj parametrów bezpośrednio w nagłówkach YAML sekcji.
list(
  plik_danych = "DANE/DANE_FINANSOWE.csv",
  zrodlo = "tabela 9 raportu Monthly Treasury Statement Departamentu Skarbu USA (Fiscal Data API)",
  etykieta_sumy = "Ogółem",
  h_walidacji = NULL  # NULL = 12 miesięcy
)
