# Mann-Kendall-Test mit Korrektur nach Hamed und Rao
source("00_setup.R")
library(modifiedmk)

d <- lade_arbeitstage()

cat("Gesamter Zeitraum\n")
print(mmkh(d$bereinigt))

cat("Februar bis November (nachträglich festgelegte Zusatzanalyse)\n")
print(mmkh(kernzeitraum(d)$bereinigt))
