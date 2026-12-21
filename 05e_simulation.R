# Prüfung (d): Monte-Carlo-Simulation (Abschnitt 6.3, Tabelle 8, Abbildung 2)

library(ggplot2)

ordner <- "ergebnisse/"
dir.create(ordner, showWarnings = FALSE)

tabelle <- read.csv("ergebnisse/effekte_und_institutionen.csv")
se      <- read.csv("ergebnisse/effekte_alle_laender.csv")
tabelle <- merge(tabelle, se[, c("land", "se")], by = "land")
tabelle[, c("land", "effekt", "se")]

indikatoren <- c(rechtsstaatlichkeit  = "Rechtsstaatlichkeit (WGI)",
                 regulierung          = "Regulierungsqualität (WGI)",
                 korruptionskontrolle = "Korruptionskontrolle (WGI)",
                 zins                 = "Zins (Prozent pro Jahr)")

# 10.000 Ziehungen
set.seed(2026)
wiederholungen <- 10000
rho_sim <- matrix(NA, nrow = wiederholungen, ncol = length(indikatoren),
                  dimnames = list(NULL, names(indikatoren)))

for (i in 1:wiederholungen) {
  neuer_effekt <- rnorm(nrow(tabelle), mean = tabelle$effekt, sd = tabelle$se)
  for (v in names(indikatoren)) {
    rho_sim[i, v] <- cor(neuer_effekt, tabelle[[v]], method = "spearman")
  }
}

# Auswertung
ergebnis <- data.frame(
  indikator        = names(indikatoren),
  gemessen         = sapply(names(indikatoren), function(v) cor(tabelle$effekt, tabelle[[v]], method = "spearman")),
  median_simuliert = apply(rho_sim, 2, median),
  anteil_positiv   = apply(rho_sim, 2, function(r) mean(r > 0)),
  anteil_negativ   = apply(rho_sim, 2, function(r) mean(r < 0)),
  untere_5_prozent = apply(rho_sim, 2, quantile, 0.05),
  obere_5_prozent  = apply(rho_sim, 2, quantile, 0.95)
)
ergebnis$richtung_gleich <- ifelse(ergebnis$gemessen > 0, ergebnis$anteil_positiv, ergebnis$anteil_negativ)

ergebnis_gerundet <- ergebnis
ergebnis_gerundet[-1] <- round(ergebnis[-1], 2)
ergebnis_gerundet

write.csv(ergebnis, paste0(ordner, "5e_simulation.csv"), row.names = FALSE)

# Abbildung
lang <- data.frame(
  indikator = factor(rep(indikatoren, each = wiederholungen), levels = indikatoren),
  rho       = as.vector(rho_sim)
)
linien <- data.frame(indikator = factor(indikatoren, levels = indikatoren), gemessen = ergebnis$gemessen)

abb <- ggplot(lang, aes(x = rho)) +
  geom_histogram(binwidth = 1 / 28, center = 0,   # bei 7 Ländern liegen mögliche Werte 1/28 auseinander
                 fill = "#b8b8b8", colour = "white", linewidth = 0.2) +
  geom_vline(xintercept = 0, linetype = "dashed", colour = "#666666", linewidth = 0.3) +
  geom_vline(data = linien, aes(xintercept = gemessen), colour = "#257de0", linewidth = 0.6) +
  facet_wrap(~indikator, ncol = 2) +
  scale_x_continuous(breaks = seq(-1, 1, 0.5), labels = scales::label_number(decimal.mark = ",")) +
  scale_y_continuous(labels = scales::label_number(big.mark = ".", decimal.mark = ",")) +
  coord_cartesian(xlim = c(-1, 1)) +
  labs(x = "Simulierte Rangkorrelation nach Spearman", y = "Anzahl der Ziehungen") +
  theme_bw(base_size = 9, base_family = "serif") +
  theme(panel.grid.minor = element_blank(),
        panel.grid.major = element_line(colour = "#ececec", linewidth = 0.3),
        strip.background = element_blank(),
        strip.text = element_text(size = 9, hjust = 0))
print(abb)

ggsave(paste0(ordner, "5e_simulation.pdf"), abb, width = 14.5, height = 11, units = "cm")
ggsave(paste0(ordner, "5e_simulation.png"), abb, width = 14.5, height = 11, units = "cm", dpi = 300, device = grDevices::png)
