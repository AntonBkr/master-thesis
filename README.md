# Urbane Wärmebelastung in Marburg

**Geodatenbasierte Modellierung räumlicher und zeitlicher Hitzemuster im Klimawandel**

R-Code zur Masterarbeit im Studiengang M.Sc. Physische Geographie, Fachbereich Geographie, Philipps-Universität Marburg (Abgabe: Dezember 2026).

Autor: **Anton Becker**

Die Lufttemperatur von 22 städtischen Sensoren (Mai bis August 2025) wird mit erklärenden Geodaten und dem stündlichen Netzwerkmittel 
des Sensornetzes kombiniert und mittels des Random-Forest-Verfahrens modelliert. Das Ergebnis sind stündliche 10-Meter-Temperaturkarten 
für das Untersuchungsgebiet, aus denen fünf Hitzeindizes abgeleitet werden.

<br>

## Inhalt des Repositorys
Im GitHub-Repository ist lediglich der Code (R-Skripte) im Ordner `src/` hinterlegt. Daten und Ergebnisse (Karten und Modelle) sind nicht im Repository enthalten,
da sie zu groß sind. Zudem sind die Stationsdaten von der Stadt Marburg bereitgestellt worden und nicht öffentlich zugänglich.
Die Daten sind also notwendig, um die Skripte ohne Probleme durchlaufen lassen zu können. 

<br>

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

<br>

## Ausführung
Um die Skripte auszuführen, müssen einige Arbeitsschritte eingehalten werden:

1. `masterarbeit.Rproj` in RStudio öffnen (damit Arbeitsordner gesetzt ist).
2. Im Setup-Skript (00) in Zeile 32 die Variable `rootDir` auf den eigenen Pfad abändern.
3. Das Setup-Skript (00) einmal ausführen, um alle benötigten Ordner und Pfade anzulegen.
4. Die Rohdaten in jedem Fall in die passenden Unterordner von `data/raw/` legen (Ordnernamen zeigen, was wohin gehört).
5. Die Skripte 01-14 **der Reihe nach** ausführen.







































