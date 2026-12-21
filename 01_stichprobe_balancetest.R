# Stichprobe und Balancetest (Abschnitt 5.1, Tabellen 3 und 4)

library(sandwich)
datei_meager <- "daten/microcredit_project_data.RData"

suppressWarnings(load(datei_meager))

studie <- c("angelucci", "attanasio", "augsberg", "banerjee",
            "crepon", "karlan", "tarozzi")
land   <- c("Mexiko", "Mongolei", "Bosnien", "Indien",
            "Marokko", "Philippinen", "Aethiopien")

# Landeswährung -> USD-KKP je zwei Wochen, Preise 2010 (Meager 2019, S. 71)
print(study_country)
umrechnung <- the_profit_standardiser_USD_PPP_per_fortnight
names(umrechnung) <- land
print(umrechnung)

hole <- function(s, variable) get0(paste0(s, "_", variable))

daten <- list()
for (i in 1:7) {
  s <- studie[i]
  d <- data.frame(
    gewinn      = hole(s, "profit") * umrechnung[i],
    zugang      = hole(s, "treatment"),
    unternehmen = hole(s, "existingbusiness"),
    kredit      = hole(s, "takeup")
  )
  # Bosnien, Philippinen: Zuteilung je Person, keine Cluster
  cl <- hole(s, "cluster_id")
  # Mongolei: zwei Gebiete heißen "Tsetserleg", daher interne Nummer
  if (is.factor(cl)) cl <- as.integer(cl)
  d$cluster <- if (is.null(cl)) NA else cl
  daten[[land[i]]] <- d
}

head(daten[["Marokko"]])
summary(daten[["Marokko"]])

# Stichprobe

tab_stichprobe <- data.frame()
for (l in land) {
  d  <- daten[[l]]
  ok <- !is.na(d$zugang) & !is.na(d$unternehmen)
  u  <- d[ok & d$unternehmen == 1, ]
  tab_stichprobe <- rbind(tab_stichprobe, data.frame(
    land            = l,
    haushalte       = sum(ok),
    mit_unternehmen = nrow(u),
    anteil          = round(100 * nrow(u) / sum(ok)),
    kredit_zugang   = round(100 * mean(u$kredit[u$zugang == 1], na.rm = TRUE)),
    kredit_kontr    = round(100 * mean(u$kredit[u$zugang == 0], na.rm = TRUE))
  ))
}
print(tab_stichprobe)

# Balancetest, Zeitpunkt der Unternehmensangabe nach Meagers Importskript und den Rohdaten

erhebung <- c(Mexiko = "nachher", Mongolei = "vorher", Bosnien = "vorher",
              Indien = "nachher", Marokko = "vorher",
              Philippinen = "alle = 1", Aethiopien = "nachher")

tab_balance <- data.frame()
for (l in land) {
  d <- daten[[l]]
  d <- d[!is.na(d$zugang) & !is.na(d$unternehmen), ]
  zeile <- data.frame(
    land         = l,
    erhebung     = erhebung[[l]],
    zugang       = round(100 * mean(d$unternehmen[d$zugang == 1]), 1),
    kontrolle    = round(100 * mean(d$unternehmen[d$zugang == 0]), 1),
    differenz_pp = NA, se_pp = NA, p = NA, cluster = NA
  )
  # Philippinen: alle Haushalte mit Unternehmen
  if (length(unique(d$unternehmen)) > 1) {
    m <- lm(unternehmen ~ zugang, data = d)
    if (all(is.na(d$cluster))) {
      V <- vcovHC(m, type = "HC1")
    } else {
      V <- vcovCL(m, cluster = ~cluster, type = "HC1")
      zeile$cluster <- length(unique(d$cluster))
    }
    b  <- unname(coef(m)["zugang"])
    se <- sqrt(V["zugang", "zugang"])
    zeile$differenz_pp <- round(100 * b, 2)
    zeile$se_pp        <- round(100 * se, 2)
    zeile$p            <- round(2 * pnorm(-abs(b / se)), 3)
  }
  tab_balance <- rbind(tab_balance, zeile)
}
print(tab_balance)

# Ausgeschlossene Haushalte
ausschluss <- do.call(rbind, lapply(land, function(l) {
  d <- daten[[l]]
  data.frame(land = l,
             ohne_zuteilung   = sum(is.na(d$zugang)),
             ohne_unternehmen = sum(!is.na(d$zugang) & is.na(d$unternehmen)))
}))
print(ausschluss)

cat("Unternehmerhaushalte insgesamt:", sum(tab_stichprobe$mit_unternehmen), "\n")

# Differenz der Kreditaufnahme (Prozentpunkte), fehlende Angaben, Cluster
aufnahme <- do.call(rbind, lapply(land, function(l) {
  u <- subset(daten[[l]], unternehmen == 1 & !is.na(zugang))
  m <- tapply(u$kredit, u$zugang, mean, na.rm = TRUE)
  data.frame(land = l, differenz = round(100 * unname(m["1"] - m["0"])),
             ohne_angabe_zugang    = sum(is.na(u$kredit[u$zugang == 1])),
             ohne_angabe_kontrolle = sum(is.na(u$kredit[u$zugang == 0])),
             cluster = if (all(is.na(u$cluster))) NA else length(unique(u$cluster)))
}))
print(aufnahme)

write.csv(tab_stichprobe, "ergebnisse/stichprobe.csv",  row.names = FALSE)
write.csv(tab_balance,    "ergebnisse/balancetest.csv", row.names = FALSE)
