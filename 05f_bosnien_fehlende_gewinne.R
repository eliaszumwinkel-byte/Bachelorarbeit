# Fehlende Gewinnangaben in Bosnien (Tabelle 11)
# Rohdaten: Augsburg u. a. (2015)

library(foreign)
library(sandwich)

zip_datei <- "daten/augsburg_2015_bosnien.zip"
ordner    <- file.path(tempdir(), "augsburg")
dateien   <- c("Analysis files_AEJApp-2013-0272/data/Followup/SECTION 6 - Business cl.dta",
               "Analysis files_AEJApp-2013-0272/data/Baseline/BL - SECTION 6 - Business cl.dta")
unzip(path.expand(zip_datei), files = dateien, exdir = ordner)

endbefragung <- read.dta(file.path(ordner, dateien[1]), convert.factors = FALSE)
basis        <- read.dta(file.path(ordner, dateien[2]), convert.factors = FALSE)
basis        <- data.frame(intervid = basis$intervid, unternehmen_vorher = basis$bm_own)

d <- merge(endbefragung, basis, by = "intervid", all.x = TRUE)
u <- d[!is.na(d$unternehmen_vorher) & d$unternehmen_vorher == 1, ]

# Grund der fehlenden Angabe
u$grund <- ifelse(!is.na(u$bm_profit), "Gewinn angegeben",
           ifelse(u$attrit == 1,        "Nicht wiederbefragt",
           ifelse(u$bm_own == 0,        "Unternehmen aufgegeben",
                                        "Unternehmen besteht, Angabe fehlt")))
tab_anzahl  <- table(u$grund, u$treatment)
tab_prozent <- round(100 * prop.table(tab_anzahl, 2), 1)
print(tab_anzahl)
print(tab_prozent)

# Effekt in vier Varianten
schaetze <- function(daten) {
  m <- lm(gewinn ~ treatment, data = daten)
  c(effekt = unname(coef(m)["treatment"]),
    se     = sqrt(vcovHC(m, type = "HC1")["treatment", "treatment"]),
    n      = nrow(daten))
}

u$gewinn <- ifelse(is.na(u$bm_profit), 0, u$bm_profit)
haupt  <- schaetze(u)
faktor <- 43.6 / haupt["effekt"]   # BAM -> USD-KKP je zwei Wochen

v1 <- u
v2 <- u[u$grund %in% c("Gewinn angegeben", "Unternehmen aufgegeben"), ]
v3 <- u[u$grund != "Nicht wiederbefragt", ]
v4 <- u[u$grund == "Gewinn angegeben", ]

varianten <- rbind(
  "(1) Alle fehlenden Gewinne null"        = schaetze(v1),
  "(2) Null nur bei aufgegebenem Unt."     = schaetze(v2),
  "(3) Ohne nicht Wiederbefragte"          = schaetze(v3),
  "(4) Ohne alle fehlenden Gewinne"        = schaetze(v4))
varianten[, c("effekt", "se")] <- varianten[, c("effekt", "se")] * faktor
print(round(varianten, 1))

# Rangkorrelationen, nur der Effekt für Bosnien ändert sich
effekte <- c(Bosnien = NA, Aethiopien = 37.7, Indien = 73.3, Mexiko = -24.6,
             Mongolei = -0.64, Marokko = 70.5, Philippinen = 66.6)
kk <- c(-0.419, -0.842, -0.231, -0.316, -0.664, -0.350, -0.663)   # Korruptionskontrolle
rs <- c(-0.292, -1.037,  0.208, -0.496, -0.275, -0.341, -0.394)   # Rechtsstaatlichkeit

for (i in 1:4) {
  effekte["Bosnien"] <- varianten[i, "effekt"]
  cat(rownames(varianten)[i], ": KK",
      round(cor(effekte, kk, method = "spearman"), 2), " RS",
      round(cor(effekte, rs, method = "spearman"), 2), "\n")
}
