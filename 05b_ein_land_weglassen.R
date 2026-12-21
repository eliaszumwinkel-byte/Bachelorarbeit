# Prüfung (a): je ein Land weglassen (Abschnitt 6.3, Tabellen 8 und 9)

ordner  <- "ergebnisse/"
dir.create(ordner, showWarnings = FALSE)

tabelle <- read.csv("ergebnisse/effekte_und_institutionen.csv")
indikatoren <- c("rechtsstaatlichkeit", "regulierung", "korruptionskontrolle", "zins")

spearman <- function(daten) {
  sapply(indikatoren, function(v) cor(daten$effekt, daten[[v]], method = "spearman"))
}

ergebnis <- data.frame(ohne = "keins (alle 7)", t(spearman(tabelle)))

for (l in tabelle$land) {
  ohne_l <- subset(tabelle, land != l)
  ergebnis <- rbind(ergebnis, data.frame(ohne = l, t(spearman(ohne_l))))
}
rownames(ergebnis) <- NULL

ergebnis_gerundet <- ergebnis
ergebnis_gerundet[indikatoren] <- round(ergebnis[indikatoren], 2)
ergebnis_gerundet

write.csv(ergebnis, paste0(ordner, "5b_ein_land_weglassen.csv"), row.names = FALSE)

haupt  <- unlist(ergebnis[1, indikatoren])
laeufe <- ergebnis[-1, ]

zusammenfassung <- data.frame(
  indikator        = indikatoren,
  hauptanalyse     = haupt,
  kleinster_wert   = sapply(indikatoren, function(v) min(laeufe[[v]])),
  groesster_wert   = sapply(indikatoren, function(v) max(laeufe[[v]])),
  vorzeichen_kippt = sapply(indikatoren, function(v) sum(sign(laeufe[[v]]) != sign(haupt[v]))),
  groesste_aenderung_ohne = sapply(indikatoren, function(v) laeufe$ohne[which.max(abs(laeufe[[v]] - haupt[v]))])
)
zusammenfassung_gerundet <- zusammenfassung
zusammenfassung_gerundet[2:4] <- round(zusammenfassung[2:4], 2)
zusammenfassung_gerundet

write.csv(zusammenfassung, paste0(ordner, "5b_zusammenfassung.csv"), row.names = FALSE)

# Kritischer Wert bei sechs Ländern, aus allen 720 Rangfolgen
alle_folgen <- function(n) {
  if (n == 1) return(matrix(1))
  p <- alle_folgen(n - 1)
  do.call(rbind, lapply(1:n, function(i) cbind(i, ifelse(p >= i, p + 1, p))))
}
rho_alle <- abs(apply(alle_folgen(6), 1, function(r) cor(1:6, r)))
werte    <- sort(unique(round(rho_alle, 10)))
kritisch <- min(werte[sapply(werte, function(w) mean(rho_alle >= w - 1e-9) <= 0.05)])
cat("Kritischer Wert bei 6 Ländern (5 Prozent, zweiseitig):", round(kritisch, 3), "\n")
