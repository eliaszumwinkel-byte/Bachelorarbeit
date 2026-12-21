# Indikatoren, Zins und Rangkorrelationen (Abschnitt 6.2, Tabelle 5)

library(readxl)

effekte <- read.csv("ergebnisse/effekte_alle_laender.csv")
effekte

# Startjahr der Kreditvergabe
startjahr <- c(Mexiko = 2009, Mongolei = 2008, Bosnien = 2009, Indien = 2006,
               Marokko = 2006, Philippinen = 2006, Aethiopien = 2003)

name_weltbank <- c(Mexiko = "Mexico", Mongolei = "Mongolia",
                   Bosnien = "Bosnia and Herzegovina", Indien = "India",
                   Marokko = "Morocco", Philippinen = "Philippines",
                   Aethiopien = "Ethiopia")

lies_wgi <- function(datei) {
  x <- as.data.frame(read_excel(datei))
  sapply(effekte$land, function(l) {
    zeile  <- x[x$`Country Name` == name_weltbank[l] & !is.na(x$`Country Name`), ]
    spalte <- grep(paste0("^", startjahr[l]), names(x))
    as.numeric(zeile[[spalte]])
  })
}

ordner_wgi <- "daten/"
effekte$startjahr           <- startjahr[effekte$land]
effekte$rechtsstaatlichkeit <- lies_wgi(paste0(ordner_wgi, "wgi_rechtsstaatlichkeit.xlsx"))
effekte$regulierung         <- lies_wgi(paste0(ordner_wgi, "wgi_regulierungsqualitaet.xlsx"))
effekte$korruptionskontrolle <- lies_wgi(paste0(ordner_wgi, "wgi_korruptionskontrolle.xlsx"))

# Zins in Prozent pro Jahr (Meager 2019, S. 61, Tab. 1)
zins <- c(Mexiko = 100, Mongolei = 24, Bosnien = 22, Indien = 24,
          Marokko = 13.5, Philippinen = 63, Aethiopien = 12)
effekte$zins <- zins[effekte$land]

tabelle <- effekte[, c("land", "startjahr", "effekt", "ki_unten", "ki_oben",
                       "rechtsstaatlichkeit", "regulierung", "korruptionskontrolle", "zins")]
tabelle_gerundet <- tabelle
tabelle_gerundet[3:8] <- round(tabelle[3:8], 2)
tabelle_gerundet

write.csv(tabelle, "ergebnisse/effekte_und_institutionen.csv", row.names = FALSE)

data.frame(land            = tabelle$land,
           rang_effekt     = rank(tabelle$effekt),
           rang_korruption = rank(tabelle$korruptionskontrolle))

cor(rank(tabelle$effekt), rank(tabelle$korruptionskontrolle))
cor(tabelle$effekt, tabelle$korruptionskontrolle, method = "spearman")

indikatoren <- c("rechtsstaatlichkeit", "regulierung", "korruptionskontrolle", "zins")
spearman <- data.frame(
  indikator = indikatoren,
  rho       = sapply(indikatoren, function(v) cor(tabelle$effekt, tabelle[[v]], method = "spearman"))
)
spearman$rho <- round(spearman$rho, 2)
spearman

write.csv(spearman, "ergebnisse/spearman_korrelationen.csv", row.names = FALSE)
