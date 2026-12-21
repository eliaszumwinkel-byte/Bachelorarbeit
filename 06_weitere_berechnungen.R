# Weitere eigene Berechnungen (Tabellen 6 und 7)

land <- c("Mexiko","Mongolei","Bosnien","Indien","Marokko","Philippinen","Aethiopien")
eff  <- c(-24.6212333882443,-0.644820958160929,43.6485034292333,73.3217418015304,70.4695168725114,66.5642790539081,37.6719912133425)
se   <- c(28.7217597797667,0.348285985350337,29.1457690429704,37.0023710666764,55.3971666582826,55.4759816476203,47.2027450972861)
kontroll <- c(39.7879020750971,-0.733758702578743,127.936256814541,69.2792844265414,113.204644144624,381.349357766527,34.7659667935375)
X <- list(CC=c(-0.3161464,-0.6637707,-0.4186179,-0.2312051,-0.3501449,-0.6627303,-0.8423423),
          RL=c(-0.4964044,-0.2754511,-0.2915661,0.207721,-0.3409254,-0.3944374,-1.0370961),
          RQ=c(0.3881443,-0.223395,-0.1969965,-0.2523854,-0.1418247,0.1653043,-1.3708781),
          Zins=c(100,24,22,24,13.5,63,12))
S <- list(CC=c(0.1736504,0.2043442,0.1883887,0.1709129,0.1869282,0.1731345,0.2180729),   # WGI-Standardfehler
          RL=c(0.1663795,0.2078898,0.176405,0.1629519,0.1801687,0.1683558,0.192444),
          RQ=c(0.203721,0.2094418,0.1928327,0.187876,0.2143247,0.203721,0.2231248))
# Abgleich mit den Ergebnissen aus 02 und 03
e2 <- read.csv("ergebnisse/effekte_alle_laender.csv"); i3 <- read.csv("ergebnisse/effekte_und_institutionen.csv")
i3 <- i3[match(land, i3$land), ]; e2 <- e2[match(land, e2$land), ]
stopifnot(all.equal(eff, e2$effekt), all.equal(se, e2$se), all.equal(kontroll, e2$mittel_ohne),
          all.equal(X$CC, i3$korruptionskontrolle, tolerance = 1e-6), all.equal(X$RL, i3$rechtsstaatlichkeit, tolerance = 1e-6),
          all.equal(X$RQ, i3$regulierung, tolerance = 1e-6), all.equal(X$Zins, i3$zins))
sp <- function(x, y) cor(x, y, method = "spearman")

cat("\n--- 1  Hauptanalyse (Abschnitt 6.2) ---\n"); print(round(sapply(X, sp, y = eff), 2))

cat("\n--- 2  Bosnien mit WGI 2008 statt 2009 (Abschnitt 5.2, Fußnote) ---\n")
X08 <- X; X08$CC[3] <- -0.442091; X08$RL[3] <- -0.373483; X08$RQ[3] <- -0.199365
print(round(sapply(X08, sp, y = eff), 2))

cat("\n--- 3  Philippinen mit Score-Fenster als Kontrolle (Abschnitt 5.2, Fußnote) ---\n")
ordner_kz <- file.path(tempdir(), "karlan")
unzip("daten/karlan_zinman_2011_philippinen.zip", exdir = ordner_kz)
datei_kz <- list.files(ordner_kz, "dataset_clean\\.dta$", recursive = TRUE, full.names = TRUE)[1]
if (!is.na(datei_kz)) {
  d <- foreign::read.dta(datei_kz, convert.factors = FALSE); d <- d[d$sample == 1, ]
  g <- rowSums(d[, paste0("fu_profit_", 1:8)], na.rm = TRUE)   # fehlend -> 0 wie Meager
  z <- as.numeric(d$css_loandecision_raw)
  ohne <- coef(lm(g ~ z))["z"]; mit <- coef(lm(g ~ z + d$lower_window))["z"]
  cat("Verhältnis mit/ohne Fenster:", round(mit / ohne, 4), " Effekt in USD-KKP:", round(eff[6] * mit / ohne, 1), "\n")
}

cat("\n--- 4  Rangkorrelationen der Indikatoren und des Zinses (Abschnitt 5.3) ---\n")
print(round(cor(do.call(cbind, X), method = "spearman"), 2))
loo <- sapply(1:7, function(i) sp(X$Zins[-i], X$RQ[-i])); names(loo) <- land
cat("Zins-RQ ohne je ein Land:\n"); print(round(loo, 2))

cat("\n--- 5  Kritische Werte (Abschnitt 5.3) ---\n")
perms <- function(n) { if (n == 1) return(matrix(1)); p <- perms(n - 1)
  do.call(rbind, lapply(1:n, function(i) cbind(i, ifelse(p >= i, p + 1, p)))) }
P7 <- perms(7); P6 <- perms(6)
r7 <- apply(P7, 1, function(r) cor(1:7, r)); r6 <- apply(P6, 1, function(r) cor(1:6, r))
cat("n=7:", sum(abs(r7) >= 1 - 6*12/336 - 1e-9), "von", nrow(P7), "erreichen 0,7857 =", round(1 - 6*12/336, 4), "\n")
cat("n=7: nächstkleinerer Wert 0,75 erreichen", round(100*mean(abs(r7) >= 0.75 - 1e-9), 1), "%\n")
cat("n=6:", sum(abs(r6) >= 1 - 6*4/210 - 1e-9), "von", nrow(P6), "erreichen 0,8857 =", round(1 - 6*4/210, 4), "\n")

cat("\n--- 6  Musterregel ohne Zusammenhang (Abschnitt 5.3) ---\n")
stabil <- apply(P7, 1, function(r) { h <- cor(1:7, r); if (h == 0) return(0)
  s <- sapply(1:7, function(i) cor(rank((1:7)[-i]), rank(r[-i])))
  if (all(sign(s) == sign(h))) sign(h) else 0 })
cat("Regel erfüllt:", sum(stabil != 0), "von 5040; davon positiv:", sum(stabil > 0), "\n")

cat("\n--- 7  Q-Test (nicht in der Arbeit verwendet) ---\n")
w <- 1/se^2; Q <- sum(w * (eff - sum(w*eff)/sum(w))^2)
cat("Q =", round(Q, 2), " p =", round(pchisq(Q, 6, lower.tail = FALSE), 3), "\n")

cat("\n--- 8  Relative Effekte und Intervall Indien (Abschnitt 6.1) ---\n")
print(setNames(round(100 * eff / kontroll), land))
cat("Indien, t mit 102 FG:", round(eff[4] + c(-1, 1) * qt(0.975, 102) * se[4], 1), "\n")

cat("\n--- 9  Trendlinien nach Theil und Sen (Abschnitt 6.2) ---\n")
for (v in names(X)) { x <- X[[v]]; s <- c()
  for (i in 1:6) for (j in (i+1):7) if (x[j] != x[i]) s <- c(s, (eff[j]-eff[i])/(x[j]-x[i]))
  cat(v, ": Änderung über den Wertebereich", round(median(s) * diff(range(x)), 1), "(Paare:", length(s), ")\n") }

cat("\n--- 10  Simulation, Prüfung (d) (Abschnitt 6.3) ---\n")
o <- order(land)
e <- eff[o]; s_e <- se[o]; Xo <- lapply(X, `[`, o); So <- lapply(S, `[`, o); ind <- which(land[o] == "Indien")
h <- sapply(Xo, sp, y = e); W <- 10000
set.seed(2026); r1 <- t(replicate(W, { ne <- rnorm(7, e, s_e); sapply(Xo, sp, y = ne) }))
cat("Nur Effekte, gleiche Richtung (%):\n"); print(round(100 * colMeans(sign(r1) == matrix(sign(h), W, 4, byrow = TRUE))))
set.seed(2026); r2 <- matrix(NA, W, 3, dimnames = list(NULL, names(So))); best <- matrix(NA, W, 2, dimnames = list(NULL, c("RL","CC")))
for (i in 1:W) { ne <- rnorm(7, e, s_e)
  for (v in names(So)) { xv <- rnorm(7, Xo[[v]], So[[v]]); r2[i, v] <- sp(xv, ne)
    if (v %in% c("RL","CC")) best[i, v] <- which.max(xv) == ind } }
cat("Mit Fehlermargen der Indikatoren (%):\n"); print(round(100 * colMeans(sign(r2) == matrix(sign(h[1:3]), W, 3, byrow = TRUE))))
cat("Indien höchster gezogener Wert (%):\n"); print(round(100 * colMeans(best)))

cat("\n--- 11  Relative Effekte ohne die Mongolei (Abschnitt 7.3) ---\n")
m <- land != "Mongolei"   # Kontrollmittel dort negativ
cat("Relative Effekte:\n"); print(round(sapply(X, function(x) sp(x[m], (eff / kontroll)[m])), 2))
cat("Absolute Effekte, dieselben sechs Länder:\n"); print(round(sapply(X, function(x) sp(x[m], eff[m])), 2))

cat("\n--- 12  Meagers geschrumpfte Effekte für Unternehmerhaushalte (Abschnitt 6.3) ---\n")
# Aus Meager (2019), S. 82, Abb. 9, Feld A abgelesen (Koordinaten der Vektorgrafik)
meager9 <- c(-22.1, -0.7, 45.0, 70.4, 62.5, 68.1, 36.5)   # Reihenfolge wie "land"
print(round(sapply(X, sp, y = meager9), 2))
i <- land != "Indien"
cat("Ohne Indien:\n"); print(round(sapply(X, function(x) sp(x[i], meager9[i])), 2))

cat("\n--- 13  Konfidenzintervalle (Abschnitt 6.2) ---\n")
unten <- eff - 1.96 * se; oben <- eff + 1.96 * se
cat("Breite in USD-KKP:\n"); print(setNames(round(oben - unten, 1), land))
paare <- combn(7, 2)
getrennt <- unten[paare[1, ]] > oben[paare[2, ]] | unten[paare[2, ]] > oben[paare[1, ]]
cat("Länderpaare ohne Überschneidung:", apply(paare[, getrennt, drop = FALSE], 2, function(p) paste(land[p], collapse = " und ")), "\n")
