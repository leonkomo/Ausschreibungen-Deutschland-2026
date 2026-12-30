# Deskriptive Statistik und Verlaufsgrafik (Arbeitstage)
source("00_setup.R")
d <- lade_arbeitstage()

x <- d$anzahl
print(round(c(N = length(x), Summe = sum(x), Mittelwert = mean(x),
              Median = median(x), SD = sd(x), Min = min(x), Max = max(x)), 2))
print(d[, .(median = median(as.numeric(anzahl))),
        by = .(wochentag = format(datum, "%u"))])   # 1 = Montag

png("output/verlauf.png", width = 17, height = 10, units = "cm", res = 300)
plot(d$datum, d$anzahl, pch = 16, cex = 0.5, xaxt = "n",
     xlab = "", ylab = "Anzahl", ylim = c(0, max(d$anzahl)))
axis(1, at = as.Date(c("2026-01-01", "2026-04-01", "2026-07-01", "2026-10-01")),
     labels = c("Januar", "April", "Juli", "Oktober"))
dev.off()
