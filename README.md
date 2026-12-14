# Urbane Wärmebelastung in Marburg

**Geodatenbasierte Modellierung räumlicher und zeitlicher Hitzemuster im Klimawandel**

R-Code zur Masterarbeit im Studiengang M.Sc. Physische Geographie, Fachbereich Geographie, Philipps-Universität Marburg (Abgabe: Dezember 2026).

Autor: **Anton Becker**

Die Lufttemperatur von 22 städtischen Sensoren (Mai bis August 2025) wird mit erklärenden Geodaten und dem stündlichen Netzwerkmittel 
des Sensornetzes kombiniert und mittels des Random-Forest-Verfahrens modelliert. Das Ergebnis sind stündliche 10-Meter-Temperaturkarten 
für das Untersuchungsgebiet, aus denen fünf Hitzeindizes abgeleitet werden.

## Inhalt des Repositorys
Im GitHub-Repository ist lediglich der Code (R-Skripte) im Ordner `src/` hinterlegt. Daten und Ergebnisse (Karten und Modelle) sind nicht im Repository enthalten,
da sie zu groß sind. Zudem sind die Stationsdaten von der Stadt Marburg bereitgestellt worden und nicht öffentlich zugänglich.
Die Daten sind also notwendig, um die Skripte ohne Probleme durchlaufen lassen zu können. 

## Voraussetzungen
Die Analyse erfolgte unter Zuhilfenahme der Programmiersprache R (Version 4.4.2). Alle benötigten Pakete werden über das "Setup-Skript" (00)
geladen und deren Versionen in `sessionInfo.txt` dokumentiert. Eine Ausnahme bildet das Paket climodr, welches manuell installiert werden muss,
weil es nicht auf CRAN liegt. 

```r
install.packages("climodr", repos = c("https://envima.r-universe.dev", "https://cloud.r-project.org"))
```

Das Paket xgboost wird in einer älteren Version (1.7) benötigt, weil neuere nicht mit caret laufen.

```r
install.packages("xgboost", repos = "https://packagemanager.posit.co/cran/2025-05-15")
```

## Ausführung
Um die Skripte auszuführen, müssen einige Arbeitsschritte eingehalten werden:

1. `masterarbeit.Rproj` in RStudio öffnen (damit der Arbeitsordner gesetzt ist).
2. Im Setup-Skript (00) in Zeile 32 die Variable `rootDir` auf den eigenen Pfad abändern.
3. Das Setup-Skript (00) einmal ausführen, um alle benötigten Ordner und Pfade anzulegen.
4. Die Rohdaten in jedem Fall in die passenden Unterordner von `data/raw/` legen (Ordnernamen zeigen, was wohin gehört).
5. Die Skripte 01-14 **der Reihe nach** ausführen.


## Übersicht der Skripte

| Skript | Inhalt |
|---|---|
| `00_setup_master.R` | Pakete laden, Pfade und Ordner festlegen|
| `01_prepare_aoi_and_reference_grid.R` | Referenzraster & Untersuchungsgebiet (AoI) erstellen |
| `02_predictor_preprocessing.R` | Datenvorverarbeitung der Prädiktoren |
| `03_predictor_stack_creation.R` | Prädiktor-Stack erstellen |
| `04_target_var_and_coords_preprocessing.R` | Datenvorverarbeitung der Zielvariable |
| `05_climodR_hourly_workflow.R` | Prädiktorenwerte an die stündlichen Stationsdaten anhängen |
| `06_static_model.R` | Erstellung des ersten statischen Modells (Baseline) |
| `07_dynamic_model.R` | Erstellung des ersten dynamischen Modells, mit Netzwerkmittel als zusätzlichem Prädiktor |
| `08_climate_indices_maps.R` | Die 5 Hitzeindex-Karten auf Basis des ersten dynamischen Modells erstellen |
| `09_dynamic_model_tuned.R` | Das in 07 erstellte dynamische Modell wird über den Parameter mtry getunt (finales Modell) |
| `10_climate_indices_maps_tuned.R` | Die 5 Hitzeindex-Karten auf Basis des getunten dynamischen Modells (finale Karten der Arbeit) |
| `11_aoa_analysis.R` | Berechnung des Dissimilarity Index (DI) und der AoA auf Basis des statischen Modells |
| `12_xgboost_model.R` | Erstellung eines XGBoost-Modells zum Vergleich mit dem getunten RF-Modell |
| `13_interaktive_karten.R` | Erstellung von interaktiven Karten |
| `14_druckabbildungen.R` | Erstellung druckbarer Abbildungen der Arbeit (richtige Farben, Kontraste und Transparenz) |


## Ordnerstruktur

```
masterarbeit/
├── src/              R-Skripte
├── data/raw/         Rohdaten (nicht im Repo)
├── data/processed/   aufbereitete Daten (AoI, Referenzraster, Prädiktoren)
├── climodR/          Projektordner von climodr (Skript 05), darin der fertige Modelldatensatz
├── modelling/        trainierte Modelle, Vorhersagen und Validierung
├── output/           Karten, Abbildungen, Tabellen und GIFs 
└── tmp/              temporäre Dateien
```


## Datenquellen

- Stationsdaten (22 Sensoren): Stadt Marburg
- DGM1: HVBG
- Hausumringe Hessen: HVBG
- Sentinel-2 L2A: Copernicus/ESA
- Imperviousness Density 2024: Copernicus HRL

Für mehr Details bezüglich der Datenherkunft der einzelnen Datenquellen siehe Tabelle 2 der Arbeit.






























