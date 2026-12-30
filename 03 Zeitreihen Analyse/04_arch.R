# ARCH-LM-Test auf den Residuen eines ARIMA-Modells
source("00_setup.R")
library(forecast)
library(FinTS)

pruefe_arch <- function(d, name) {
  m <- auto.arima(log1p(d$anzahl), xreg = wochentag_dummies(d$datum),
                  seasonal = FALSE)
  cat("\n=====", name, "=====\n")
  print(m)
  # Restautokorrelation des Mittelwertmodells prüfen
  print(Box.test(residuals(m), lag = 10, type = "Ljung-Box"))
  for (l in c(1, 2, 5, 10)) print(ArchTest(residuals(m), lags = l))
}

d <- lade_arbeitstage()
pruefe_arch(d, "Gesamter Zeitraum")
pruefe_arch(kernzeitraum(d), "Februar bis November")
