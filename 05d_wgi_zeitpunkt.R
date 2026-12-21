# Bosnien mit WGI-Werten von 2008 (Abschnitt 5.2, Fußnote)

library(readxl)

ordner     <- "ergebnisse/"
ordner_wgi <- "daten/"
dir.create(ordner, showWarnings = FALSE)

tabelle <- read.csv("ergebnisse/effekte_und_institutionen.csv")
indikatoren <- c("rechtsstaatlichkeit", "regulierung", "korruptionskontrolle", "zins")

spearman <- function(daten) {
  sapply(indikatoren, function(v) cor(daten$effekt, daten[[v]], method = "spearman"))
}
vergleich <- data.frame(indikator = indikatoren, hauptanalyse = spearman(tabelle))

wgi_wert <- function(datei, land_englisch, jahr) {
  x <- as.data.frame(read_excel(paste0(ordner_wgi, datei)))
  zeile <- x[x$`Country Name` == land_englisch & !is.na(x$`Country Name`), ]
  as.numeric(zeile[[grep(paste0("^", jahr), names(x))]])
}

variante_a <- tabelle
b <- variante_a$land == "Bosnien"
variante_a$rechtsstaatlichkeit[b]  <- wgi_wert("wgi_rechtsstaatlichkeit.xlsx",   "Bosnia and Herzegovina", 2008)
variante_a$regulierung[b]          <- wgi_wert("wgi_regulierungsqualitaet.xlsx", "Bosnia and Herzegovina", 2008)
variante_a$korruptionskontrolle[b] <- wgi_wert("wgi_korruptionskontrolle.xlsx", "Bosnia and Herzegovina", 2008)

rbind(startjahr_2009 = tabelle[b, indikatoren[1:3]], jahr_2008 = variante_a[b, indikatoren[1:3]])

vergleich$bosnien_2008 <- spearman(variante_a)

vergleich_gerundet <- vergleich
vergleich_gerundet[-1] <- round(vergleich[-1], 2)
vergleich_gerundet

write.csv(vergleich, paste0(ordner, "5d_spearman_vergleich.csv"), row.names = FALSE)
