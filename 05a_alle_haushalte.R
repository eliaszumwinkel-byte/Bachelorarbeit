# Prüfung (b): alle Haushalte (Abschnitt 6.3, Tabellen 8 und 10)

library(sandwich)
load("daten/microcredit_project_data.RData")

ordner <- "ergebnisse/"
dir.create(ordner, showWarnings = FALSE)

laender <- data.frame(
  land   = c("Mexiko", "Mongolei", "Bosnien", "Indien", "Marokko", "Philippinen", "Aethiopien"),
  studie = c("angelucci", "attanasio", "augsberg", "banerjee", "crepon", "karlan", "tarozzi")
)

effekte_alle_hh <- data.frame()

for (i in 1:7) {
  studie <- laender$studie[i]

  daten <- data.frame(
    gewinn = get(paste0(studie, "_profit")) * the_profit_standardiser_USD_PPP_per_fortnight[i],
    zugang = get(paste0(studie, "_treatment"))
  )
  cluster <- get0(paste0(studie, "_cluster_id"))
  if (is.factor(cluster)) cluster <- as.integer(cluster)
  daten$dorf <- if (is.null(cluster)) NA else cluster

  daten <- subset(daten, !is.na(zugang) & !is.na(gewinn))

  modell <- lm(gewinn ~ zugang, data = daten)
  effekt <- unname(coef(modell)["zugang"])
  if (is.null(cluster)) {
    se <- sqrt(vcovHC(modell, type = "HC1")["zugang", "zugang"])
  } else {
    se <- sqrt(vcovCL(modell, cluster = ~dorf, type = "HC1")["zugang", "zugang"])
  }

  effekte_alle_hh <- rbind(effekte_alle_hh, data.frame(
    land = laender$land[i], n = nrow(daten), effekt = effekt, se = se,
    ki_unten = effekt - 1.96 * se, ki_oben = effekt + 1.96 * se
  ))
}

effekte_alle_hh_gerundet <- effekte_alle_hh
effekte_alle_hh_gerundet[3:6] <- round(effekte_alle_hh[3:6], 1)
effekte_alle_hh_gerundet

write.csv(effekte_alle_hh, paste0(ordner, "5a_effekte_alle_haushalte.csv"), row.names = FALSE)

institutionen <- read.csv("ergebnisse/effekte_und_institutionen.csv")
tabelle <- merge(institutionen, effekte_alle_hh[, c("land", "effekt")],
                 by = "land", suffixes = c("_unternehmen", "_alle_hh"))

# Meager (2019), Online-Anhang, Tab. C.2
meager_c2 <- c(Mexiko = -0.77, Mongolei = -0.34, Bosnien = 11.27, Indien = 8.09,
               Marokko = 9.04, Philippinen = 15.01, Aethiopien = 5.29)
tabelle$effekt_meager <- meager_c2[tabelle$land]

tabelle[, c("land", "effekt_unternehmen", "effekt_alle_hh", "effekt_meager")]

# Rangkorrelationen
indikatoren <- c("rechtsstaatlichkeit", "regulierung", "korruptionskontrolle", "zins")
spearman <- function(effekt) {
  sapply(indikatoren, function(v) cor(tabelle[[effekt]], tabelle[[v]], method = "spearman"))
}

vergleich <- data.frame(
  indikator      = indikatoren,
  hauptanalyse   = spearman("effekt_unternehmen"),
  alle_haushalte = spearman("effekt_alle_hh"),
  meager_c2      = spearman("effekt_meager")
)
vergleich$vorzeichen_gleich <- sign(vergleich$hauptanalyse) == sign(vergleich$alle_haushalte)

vergleich_gerundet <- vergleich
vergleich_gerundet[2:4] <- round(vergleich[2:4], 2)
vergleich_gerundet

write.csv(vergleich, paste0(ordner, "5a_spearman_vergleich.csv"), row.names = FALSE)
