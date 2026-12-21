# Abbildung 1

library(ggplot2)
library(ggrepel)

ordner <- "ergebnisse/"

daten <- read.csv(paste0(ordner, "effekte_und_institutionen.csv"))
daten$name <- ifelse(daten$land == "Aethiopien", "Äthiopien", daten$land)
daten

indikatoren <- c(korruptionskontrolle = "Korruptionskontrolle (WGI)",
                 rechtsstaatlichkeit  = "Rechtsstaatlichkeit (WGI)",
                 regulierung          = "Regulierungsqualität (WGI)",
                 zins                 = "Zins (Prozent pro Jahr)")

# Trendlinie nach Theil und Sen

theil_sen <- function(x, y) {
  paare <- combn(length(x), 2)
  dx <- x[paare[2, ]] - x[paare[1, ]]
  dy <- y[paare[2, ]] - y[paare[1, ]]
  steigungen <- (dy / dx)[dx != 0]
  b <- median(steigungen)
  a <- median(y - b * x)
  c(achsenabschnitt = a, steigung = b)
}

trend <- data.frame()
for (v in names(indikatoren)) {
  ts  <- theil_sen(daten[[v]], daten$effekt)
  ols <- coef(lm(daten$effekt ~ daten[[v]]))
  trend <- rbind(trend, data.frame(
    indikator          = v,
    spearman_rho       = cor(daten$effekt, daten[[v]], method = "spearman"),
    theilsen_achse     = unname(ts["achsenabschnitt"]),
    theilsen_steigung  = unname(ts["steigung"]),
    ols_steigung       = unname(ols[2])
  ))
}
trend_gerundet <- trend
trend_gerundet[2:5] <- round(trend[2:5], 2)
trend_gerundet

lang <- do.call(rbind, lapply(names(indikatoren), function(v) {
  data.frame(name = daten$name, effekt = daten$effekt,
             ki_unten = daten$ki_unten, ki_oben = daten$ki_oben,
             indikator = v, wert = daten[[v]])
}))

komma <- function(z, n = 2) formatC(z, format = "f", digits = n, decimal.mark = ",")
ueberschrift <- paste0(indikatoren[trend$indikator], "\nRangkorrelation nach Spearman: ", komma(trend$spearman_rho))
names(ueberschrift) <- trend$indikator
lang$feld <- factor(ueberschrift[lang$indikator], levels = ueberschrift)

linien <- do.call(rbind, lapply(seq_len(nrow(trend)), function(i) {
  v <- trend$indikator[i]
  x <- range(daten[[v]])
  data.frame(feld = factor(ueberschrift[v], levels = ueberschrift),
             x = x[1], xend = x[2],
             y = trend$theilsen_achse[i] + trend$theilsen_steigung[i] * x[1],
             yend = trend$theilsen_achse[i] + trend$theilsen_steigung[i] * x[2])
}))

# Abbildung
abb <- ggplot(lang, aes(x = wert, y = effekt)) +
  geom_hline(yintercept = 0, linetype = "dashed", colour = "#666666", linewidth = 0.3) +
  geom_errorbar(aes(ymin = ki_unten, ymax = ki_oben),
                width = 0, colour = "#9c9c9c", linewidth = 0.4) +
  geom_segment(data = linien, aes(x = x, xend = xend, y = y, yend = yend),
               inherit.aes = FALSE, colour = "#257de0", linewidth = 0.6) +
  geom_point(size = 1.8, colour = "#191919") +
  geom_text_repel(aes(label = name), size = 2.6, family = "serif", colour = "#191919",
                  bg.colour = "white", bg.r = 0.15,
                  seed = 1, box.padding = 0.3, point.padding = 0.2,
                  min.segment.length = 0.3, segment.colour = "#9c9c9c", segment.size = 0.2) +
  facet_wrap(~feld, scales = "free_x", ncol = 2) +
  scale_x_continuous(labels = scales::label_number(decimal.mark = ",", big.mark = "."),
                     expand = expansion(mult = 0.12)) +
  scale_y_continuous(labels = scales::label_number(decimal.mark = ",", big.mark = ".")) +
  labs(x = NULL, y = "Effekt auf den Gewinn (USD-KKP je zwei Wochen)") +
  theme_bw(base_size = 9, base_family = "serif") +
  theme(panel.grid.minor = element_blank(),
        panel.grid.major = element_line(colour = "#ececec", linewidth = 0.3),
        strip.background = element_blank(),
        strip.text = element_text(size = 9, hjust = 0, colour = "#191919"),
        axis.text = element_text(colour = "#191919"))

print(abb)

ggsave(paste0(ordner, "abb_effekte_institutionen.pdf"), abb, width = 14.5, height = 14, units = "cm")
ggsave(paste0(ordner, "abb_effekte_institutionen.png"), abb, width = 14.5, height = 14, units = "cm", dpi = 300, device = grDevices::png)
write.csv(trend, paste0(ordner, "trendlinien.csv"), row.names = FALSE)
