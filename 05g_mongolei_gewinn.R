# Gewinne in der Mongolei (Anhang B)
# profit_j = gemeinsam geführte Unternehmen (wie Meager), profit = alle Unternehmen

library(foreign)

datei <- "daten/attanasio_processed_for_rm_analysis.dta"
d <- read.dta(path.expand(datei), convert.factors = FALSE)

d <- d[d$followup == 1, ]   # Endbefragung (wie Meager)
d <- d[d$BLenterprise == 1, ]
d$zugang <- as.numeric(d$treatment != 0)   # Einzel- und Gruppenkredit = Zugang

faktor <- 1 / 26 / 513.24   # Jahr -> zwei Wochen, MNT -> USD-KKP

mittel <- function(v) tapply(d[[v]], d$zugang, mean, na.rm = TRUE) * faktor
cat("Nur gemeinsame Unternehmen (profit_j): Kontrolle", round(mittel("profit_j")[1], 2),
    " Effekt", round(diff(mittel("profit_j")), 2), "\n")
cat("Alle Unternehmen (profit):             Kontrolle", round(mittel("profit")[1], 2),
    " Effekt", round(diff(mittel("profit")), 2), "\n")
