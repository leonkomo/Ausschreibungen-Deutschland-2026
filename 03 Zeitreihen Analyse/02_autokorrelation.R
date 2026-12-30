# Autokorrelation und Ljung-Box-Test (wochentagsbereinigt)
source("00_setup.R")
library(ggplot2)

d <- lade_arbeitstage()
reihen <- list(gesamt = d$bereinigt, feb_nov = kernzeitraum(d)$bereinigt)

werte <- data.frame(lag = 1:20, sapply(reihen, function(x)
  round(acf(x, lag.max = 20, plot = FALSE)$acf[-1], 3)))
print(werte, row.names = FALSE)
fwrite(werte, "output/autokorrelation.csv", sep = ";")

for (name in names(reihen)) {
  for (l in c(5, 10, 20)) {
    t <- Box.test(reihen[[name]], lag = l, type = "Ljung-Box")
    cat(name, "Lag", l, ": Chi2 =", round(t$statistic, 2),
        ", p =", format.pval(t$p.value, digits = 3), "\n")
  }
}

grenze <- 1.96 / sqrt(length(reihen$gesamt))
p <- ggplot(werte, aes(lag, gesamt)) +
  geom_col(width = 0.5, fill = "#2F4B7C") +
  geom_hline(yintercept = 0, linewidth = 0.3) +
  geom_hline(yintercept = c(-grenze, grenze), linetype = "dashed",
             colour = "grey50") +
  scale_x_continuous(breaks = c(1, 5, 10, 15, 20)) +
  labs(x = "Lag (Arbeitstage)", y = "Autokorrelation") +
  theme_minimal(base_size = 11) +
  theme(panel.grid.minor = element_blank(),
        panel.grid.major.x = element_blank())
ggsave("output/acf.png", p, width = 16, height = 9, units = "cm",
       dpi = 300, bg = "white")
