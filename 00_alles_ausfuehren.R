# Führt alle Schritte der Analyse nacheinander aus.
# Vorher das Arbeitsverzeichnis auf diesen Ordner setzen, z. B. in RStudio:
#   Session > Set Working Directory > To Source File Location
#
# Pakete einmalig installieren:
#   install.packages(c("sandwich", "readxl", "ggplot2", "ggrepel", "scales", "foreign"))

if (!file.exists("daten/microcredit_project_data.RData"))
  stop("Bitte das Arbeitsverzeichnis auf den Ordner mit dieser Datei setzen.")
dir.create("ergebnisse", showWarnings = FALSE)

sink("ergebnisse/protokoll.txt", split = TRUE)
for (skript in sort(list.files(".", "^0[1-6].*\\.R$"))) {
  cat("\n==========", skript, "==========\n")
  suppressWarnings(source(skript, local = new.env(), print.eval = TRUE, encoding = "UTF-8"))
}
cat("\n"); print(sessionInfo())
sink()
