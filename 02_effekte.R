# Effekte je Land (Abschnitt 6.1, Tabelle 1)

library(sandwich)
load("daten/microcredit_project_data.RData")

laender <- data.frame(
  land   = c("Mexiko", "Mongolei", "Bosnien", "Indien", "Marokko", "Philippinen", "Aethiopien"),
  studie = c("angelucci", "attanasio", "augsberg", "banerjee", "crepon", "karlan", "tarozzi")
)

alle_ergebnisse <- data.frame()

for (i in 1:7) {

  land   <- laender$land[i]
  studie <- laender$studie[i]

  daten <- data.frame(
    gewinn      = get(paste0(studie, "_profit")),
    zugang      = get(paste0(studie, "_treatment")),
    unternehmen = get(paste0(studie, "_existingbusiness"))
  )
  cluster <- get0(paste0(studie, "_cluster_id"))
  # Mongolei: zwei Gebiete heißen "Tsetserleg", daher interne Nummer
  if (is.factor(cluster)) cluster <- as.integer(cluster)
  daten$dorf <- if (is.null(cluster)) NA else cluster

  daten$gewinn <- daten$gewinn * the_profit_standardiser_USD_PPP_per_fortnight[i]

  # Nur Haushalte mit Unternehmen und bekanntem Zugang
  untern <- subset(daten, unternehmen == 1 & !is.na(zugang))

  modell <- lm(gewinn ~ zugang, data = untern)
  effekt <- unname(coef(modell)["zugang"])

  if (is.null(cluster)) {
    se <- sqrt(vcovHC(modell, type = "HC1")["zugang", "zugang"])
    art <- "robust"
  } else {
    se <- sqrt(vcovCL(modell, cluster = ~dorf, type = "HC1")["zugang", "zugang"])
    art <- "geclustert"
  }

  # 95-Prozent-Konfidenzintervall: Effekt plus/minus 1,96 mal Standardfehler
  ergebnis <- data.frame(
    land        = land,
    n_mit       = sum(untern$zugang == 1),
    n_ohne      = sum(untern$zugang == 0),
    mittel_mit  = mean(untern$gewinn[untern$zugang == 1]),
    mittel_ohne = mean(untern$gewinn[untern$zugang == 0]),
    effekt      = effekt,
    se          = se,
    ki_unten    = effekt - 1.96 * se,
    ki_oben     = effekt + 1.96 * se,
    se_art      = art
  )

  alle_ergebnisse <- rbind(alle_ergebnisse, ergebnis)
}

alle_ergebnisse_gerundet <- alle_ergebnisse
zahlen <- c("mittel_mit", "mittel_ohne", "effekt", "se", "ki_unten", "ki_oben")
alle_ergebnisse_gerundet[zahlen] <- round(alle_ergebnisse[zahlen], 1)
alle_ergebnisse_gerundet

write.csv(alle_ergebnisse, "ergebnisse/effekte_alle_laender.csv", row.names = FALSE)
