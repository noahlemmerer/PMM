# Praxistest 5AHWIT, 9.12.2026 — Aufgabe 1: Teiglinge in der Bäckerei
library(tidyverse)

# 2. Einlesen: Trennzeichen ";" und Dezimalkomma -> read_csv2()
teiglinge <- read_csv2("daten/teiglinge.csv")
head(teiglinge)   # Kontrolle: erste Gewichte 79.3, 79.3, 79.9, 79.8 (nicht 793!)
summary(teiglinge$gewicht_g)

# 3. Spalte is_ok: Sollgewicht 80 g, Toleranz ± 1,5 g (78,5 g bis 81,5 g)
#    fehlende Gewichte bleiben NA
teiglinge <- teiglinge |>
  mutate(is_ok = if_else(is.na(gewicht_g), NA,
                         if_else(abs(gewicht_g - 80) > 1.5,
                                 "ausserhalb", "in_Toleranz")))

count(teiglinge, is_ok)

# 4. Kreuztabelle Backlinie x is_ok und Chi-Quadrat-Test
tab <- table(teiglinge$linie, teiglinge$is_ok)
tab
chisq.test(tab)
