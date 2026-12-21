# Prüfung (c): ohne aufgefüllte Nullen (Abschnitt 6.3, Tabellen 8 und 10)

library(sandwich)
load("daten/microcredit_project_data.RData")

ordner <- "ergebnisse/"
dir.create(ordner, showWarnings = FALSE)

laender <- data.frame(
  land   = c("Mexiko", "Mongolei", "Bosnien", "Indien", "Marokko", "Philippinen", "Aethiopien"),
  studie = c("angelucci", "attanasio", "augsberg", "banerjee", "crepon", "karlan", "tarozzi")
)

effekte_ohne_nullen <- data.frame()

for (i in 1:7) {
  studie <- laender$studie[i]

  daten <- data.frame(
    gewinn      = get(paste0(studie, "_profit_non_imputed")) * the_profit_standardiser_USD_PPP_per_fortnight[i],
    zugang      = get(paste0(studie, "_treatment")),
    unternehmen = get(paste0(studie, "_existingbusiness"))
  )
  cluster <- get0(paste0(studie, "_cluster_id"))
  if (is.factor(cluster)) cluster <- as.integer(cluster)
  daten$dorf <- if (is.null(cluster)) NA else cluster

  untern <- subset(daten, unternehmen == 1 & !is.na(zugang))

  fehlt_mit  <- mean(is.na(untern$gewinn[untern$zugang == 1]))
  fehlt_ohne <- mean(is.na(untern$gewinn[untern$zugang == 0]))

  untern <- subset(untern, !is.na(gewinn))

  modell <- lm(gewinn ~ zugang, data = untern)
  effekt <- unname(coef(modell)["zugang"])
  if (is.null(cluster)) {
    se <- sqrt(vcovHC(modell, type = "HC1")["zugang", "zugang"])
  } else {
    se <- sqrt(vcovCL(modell, cluster = ~dorf, type = "HC1")["zugang", "zugang"])
  }

  effekte_ohne_nullen <- rbind(effekte_ohne_nullen, data.frame(
    land = laender$land[i], n = nrow(untern),
    fehlend_mit_zugang_prozent  = 100 * fehlt_mit,
    fehlend_ohne_zugang_prozent = 100 * fehlt_ohne,
    effekt = effekt, se = se,
    ki_unten = effekt - 1.96 * se, ki_oben = effekt + 1.96 * se
  ))
}

effekte_ohne_nullen_gerundet <- effekte_ohne_nullen
effekte_ohne_nullen_gerundet[3:8] <- round(effekte_ohne_nullen[3:8], 1)
effekte_ohne_nullen_gerundet

write.csv(effekte_ohne_nullen, paste0(ordner, "5c_effekte_ohne_nullen.csv"), row.names = FALSE)

# Rangkorrelationen
institutionen <- read.csv("ergebnisse/effekte_und_institutionen.csv")
tabelle <- merge(institutionen, effekte_ohne_nullen[, c("land", "effekt")],
                 by = "land", suffixes = c("_haupt", "_ohne_nullen"))
tabelle[, c("land", "effekt_haupt", "effekt_ohne_nullen")]

indikatoren <- c("rechtsstaatlichkeit", "regulierung", "korruptionskontrolle", "zins")
spearman <- function(effekt) {
  sapply(indikatoren, function(v) cor(tabelle[[effekt]], tabelle[[v]], method = "spearman"))
}

vergleich <- data.frame(
  indikator    = indikatoren,
  hauptanalyse = spearman("effekt_haupt"),
  ohne_nullen  = spearman("effekt_ohne_nullen")
)
vergleich$vorzeichen_gleich <- sign(vergleich$hauptanalyse) == sign(vergleich$ohne_nullen)

vergleich_gerundet <- vergleich
vergleich_gerundet[2:3] <- round(vergleich[2:3], 2)
vergleich_gerundet

write.csv(vergleich, paste0(ordner, "5c_spearman_vergleich.csv"), row.names = FALSE)

# Fehlende Gewinnangaben insgesamt (Abschnitt 5.2)
fehlend <- do.call(rbind, lapply(seq_len(nrow(laender)), function(i) {
  s <- laender$studie[i]
  u <- get(paste0(s, "_existingbusiness")) %in% 1 & !is.na(get(paste0(s, "_treatment")))
  g <- get(paste0(s, "_profit_non_imputed"))[u]
  data.frame(land = laender$land[i], haushalte = sum(u), gewinn_fehlt = sum(is.na(g)),
             prozent = round(100 * mean(is.na(g))))
}))
print(fehlend)
