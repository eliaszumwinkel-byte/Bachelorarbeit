# Code zur Bachelorarbeit

Elias zum Winkel: Die Rolle institutioneller Qualität für die Wirksamkeit von Mikrokrediten. Universität Bonn, 2026.

## Ausführen

1. R installieren (getestet mit R 4.3.3) und einmalig die Pakete:
   `install.packages(c("sandwich", "readxl", "ggplot2", "ggrepel", "scales", "foreign"))`
2. Das Arbeitsverzeichnis auf diesen Ordner setzen.
3. `source("00_alles_ausfuehren.R")` ausführen.

Alle Ergebnisse stehen danach im Ordner `ergebnisse`, die gesamte Ausgabe in `ergebnisse/protokoll.txt`. Die Skripte bauen aufeinander auf und laufen in der Reihenfolge ihrer Nummern.

## Welches Skript erzeugt was?

| Skript | Ergebnis in der Arbeit |
|---|---|
| `01_stichprobe_balancetest.R` | Tabellen 3 und 4 |
| `02_effekte.R` | Tabelle 1 |
| `03_institutionen.R` | Tabelle 5, Rangkorrelationen der Hauptanalyse (Abschnitt 6.2) |
| `04_abbildung.R` | Abbildung 1 |
| `05a_alle_haushalte.R` | Prüfung (b), Tabellen 8 und 10 |
| `05b_ein_land_weglassen.R` | Prüfung (a), Tabellen 8 und 9 |
| `05c_ohne_aufgefuellte_nullen.R` | Prüfung (c), Tabellen 8 und 10, fehlende Gewinne (Abschnitt 5.2) |
| `05d_wgi_zeitpunkt.R` | Bosnien mit Werten von 2008 (Fußnote in Abschnitt 5.2) |
| `05e_simulation.R` | Prüfung (d), Tabelle 8, Abbildung 2 |
| `05f_bosnien_fehlende_gewinne.R` | Tabelle 11 |
| `05g_mongolei_gewinn.R` | Gewinne in der Mongolei (Anhang B) |
| `06_weitere_berechnungen.R` | Tabellen 6 und 7, Prüfung (d) mit Fehlermargen (Tabelle 8) |

Tabelle 2 enthält keine Berechnung.

## Daten

Die Daten sind hier nicht enthalten. Zum Ausführen einen Ordner `daten` anlegen und die folgenden Dateien unter diesen Namen hineinlegen. Das Replikationspaket ist über die Artikelseite abrufbar, die Indikatoren über www.govindicators.org.

| Datei in `daten` | Herkunft |
|---|---|
| `microcredit_project_data.RData` | Replikationspaket zu Meager (2019), https://doi.org/10.1257/app.20170299 |
| `attanasio_processed_for_rm_analysis.dta` | Studie Mongolei, aus demselben Paket |
| `augsburg_2015_bosnien.zip` | Studie Bosnien und Herzegowina, aus demselben Paket |
| `karlan_zinman_2011_philippinen.zip` | Studie Philippinen, aus demselben Paket |
| `wgi_*.xlsx` | Weltbank, Worldwide Governance Indicators, Revision 2025, abgerufen am 22.10.2026 |

Von Hand eingetragen sind die Zinssätze (Meager 2019, S. 61), Meagers geschrumpfte Effekte (Online-Anhang, Tab. C.2, und S. 82, Abb. 9) sowie die Standardfehler der Indikatoren (Weltbank, Worldwide Governance Indicators, Revision 2025).
