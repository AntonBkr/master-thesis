# ==============================================================================
# 08_climate_indices_maps.R
# Klimaindex-Karten (dynamisches Modell)
# ------------------------------------------------------------------------------
# Autor:   Anton Becker
# Version: 1.0
# Datum:   15.12.2026
# Ziel:    Klimaindizes aus den stündlichen Karten berechnen und als Karten
#          speichern: Hitzetage, Tropennächte, mittlere Nachttemperatur,
#          heiße Stunden, Wärmebelastungsindex (nachts)
# Input:   stündliche Karten Ta_200_dynamic_*.tif (aus 07),
#          station_coordinates_climodR.csv (aus 04)
# Output:  hitze_tage_karte, tropen_naechte_karte, nacht_temp_karte,
#          heisse_stunden_karte, waermebelastung_karte (je .tif + .png)
# KI:      Code selbst geschrieben, mit Claude (Anthropic) überarbeitet
# ==============================================================================


# ------------------------------------------------------------------------------
# 0. Setup laden & daten einladen
# ------------------------------------------------------------------------------

source("src/00_setup_master.R")


# ------------------------------------------------------------------------------
# 1. Pre-Work
# ------------------------------------------------------------------------------

## 1.1 stündliche temperatur-karten einladen (tifs)-----------------------------

hourly_tif_path <- list.files(
  envrmt$path_dynamic_tif,
  pattern = "\\.tif$",
  full.names = TRUE
)

hourly_tif_data <- terra::rast(hourly_tif_path)


## 1.2 Metadaten-Tabelle bauen--------------------------------------------------

# Ziel: Tabelle mit einer zeile pro layer mit "datetime", "date", "hour":

# Datum/Uhrzeit aus dem Dateinamen extrahieren
# > "Ta_200_dynamic_2025-05-01_00-00-00.tif" -> "2025-05-01_00-00-00"
hourly_time <- str_extract(hourly_tif_path, "[0-9]{4}-[0-9]{2}-[0-9]{2}_[0-9]{2}-[0-9]{2}-[0-9]{2}")
print(head(hourly_time))


# Datum-Teil und Zeit-Teil am Unterstrich trennen
time_parts <- str_split_fixed(hourly_time, "_", n = 2)
head(time_parts)


# Bindestriche in der Uhrzeit zu Doppelpunkten machen
time_fixed <- gsub("-", ":", time_parts[, 2])
head(time_fixed)


# Beides mit Leerzeichen (default) wieder zusammenfügen, dann parsen:
datetime_string <- paste(time_parts[, 1], time_fixed)
head(datetime_string)


# zeit parsen
hourly_datetime <- lubridate::ymd_hms(datetime_string, tz = "Europe/Berlin")
head(hourly_datetime)


# date & hour aus hourly_datetime ableiten -> alles zusammen in eine Tabelle 
hourly_meta <- tibble::tibble(
  layer_index = seq_along(hourly_datetime),
  datetime = hourly_datetime,
  # ohne timezone angabe wäre UTC übernommen worden
  date = as.Date(hourly_datetime, tz = "Europe/Berlin"),  
  hour = lubridate::hour(hourly_datetime)
)


# check
head(hourly_meta)
dim(hourly_meta) 



## 1.3 Night ID erstellen und einfügen in "hourly_meta"-------------------------

# Ziel: neue spalte "night_id" in "hourly_meta" erstellen
  # -> alle stunden derselben Nacht denselben Wert geben 
  # -> auch wenn über 2 Tage verteilt

# Vorbereitung/Übersicht -> drei Kategorien von Stunden:
  # Abend-Teil einer Nacht (18-23 Uhr) -> bedingung = hour >= 18
  # Morgen-Teil einer Nacht (0-5 Uhr)  -> bedingung = hour < 6
  # tagsüber (zwischen 6 und 18 uhr)   -> Rest (NA)

hourly_meta <- hourly_meta %>%
  dplyr::mutate(
    night_id = dplyr::case_when(
      hour >= 18 ~ date,  # wenn hour >=18, dann gehört der Abend zur Nacht DIESES Datums
      hour < 6 ~  date - 1, # der Morgen gehört zur Nacht des VORTAGS (deswegen - 1)
      TRUE ~ NA # tagsüber = keine nacht -> NAs
    )
  )

# Kontrolle: erste Nächte (Stunden pro Nacht) (> "sanity check")
hourly_meta %>%
  dplyr::filter(!is.na(night_id)) %>%
  dplyr::count(night_id) %>%
  head()

# Kontrolle: letzte Nächte
hourly_meta %>%
  dplyr::filter(!is.na(night_id)) %>%
  dplyr::count(night_id) %>%
  tail()

# Rand-Effekt(s. sanity check): erste und letzte Nacht haben nur 6 statt 12 Std
# -> 2025-04-30: nur 6 Std (Morgen-Teil), weil Untersuchungszeitraum erst
# am 01.05. 00 Uhr beginnt -> keine Abendstunden (18-23 Uhr) vom 30.04 vorhanden
# -> 2025-08-31: nur 6 Std (Abend-Teil), weil Zeitraum am 01.09 00 Uhr endet


## 1.4 Tagesmaxima pro Tag berechnen (2.898 Stunden -> 121 Tage)----------------

daily_max_stack <- terra::tapp(hourly_tif_data, index = hourly_meta$date, fun = "max")
# = 121 Layer (ein Tagesmaximum PRO TAG)


# ------------------------------------------------------------------------------
# 2. Karte A: Anzahl Hitzetage
# ------------------------------------------------------------------------------

## 2.1 Schwellenwert 30 °C anwenden (Hitzetag ja/nein)--------------------------

# für jede Zelle & jeden Tag prüfen: war der Wert >= 30?
hitze_tage <- daily_max_stack >= 30
print(hitze_tage)

# nlyr = 121 statt 123 (Mai-August): Datenlücke vom 05.06. 19 Uhr bis
# 08.06. 0 Uhr (54 Std) -> 06. und 07.06. fehlen komplett


## 2.2 Über alle Tag-Layer summieren--------------------------------------------

# nicht mehr pro Tag ein Ergebnis, sondern einen einzigen Wert pro Zelle
# "an wie vielen der ~121 Tage wars an dieser Stelle ein Hitzetag?"
hitze_tage_karte <- terra::app(hitze_tage, fun = "sum")
print(hitze_tage_karte)
plot(hitze_tage_karte)


## 2.3 Hitzetage-Karte speichern (TIF & PNG)------------------------------------

# TIF speichern
terra::writeRaster(
  hitze_tage_karte,
  file.path(envrmt$path_maps, "hitze_tage_karte.tif"),
  overwrite = TRUE
)


# PNG speichern, mit Titel & Legende & Stationspunkten
png(
  filename = file.path(envrmt$path_maps, "hitze_tage_karte.png"),
  width = 2000, height = 1600, res = 250
)


terra::plot(
  hitze_tage_karte,
  main = "",    # kein automatischer Titel (Kollisionsgefahr)
  plg = list(title = "Anzahl Tage", title.cex = 0.8),
  mar = c(3, 3, 4, 6)
)


title(main = "Marburg: Anzahl Hitzetage (Tmax >= 30°C), Mai-August", font.main = 2, cex.main = 1.1)


coords_points <- read.csv(
  file.path(envrmt$path_processed_stations, "station_coordinates_climodR.csv")
)


points(unique(coords_points[, c("x", "y")]), pch = 16, cex = 0.5)


dev.off()


# ------------------------------------------------------------------------------
# 3. Karte B: Anzahl Tropennächte
# ------------------------------------------------------------------------------

## 3.1 Nacht-Layer aus dem Stack rausfiltern------------------------------------

# Positionen der Layer, bei denen night_id nicht NA
night_positions <- which(!is.na(hourly_meta$night_id))

# der gefilterte Stack (nur Nachtstunden)
night_layer <- hourly_tif_data[[night_positions]] 

# passenden night_id-Werte dazu
night_index <- hourly_meta$night_id[night_positions] 


## 3.2 Nachtminima berechnen & Tropennächte aufsummieren------------------------

# Nachtminimum pro Zelle berechnen 
tropical_night_stack <- terra::tapp(night_layer, index = night_index, fun = "min")


# Schwellenwert anwenden
tropen_naechte <- tropical_night_stack >= 20


# über alle Nacht-Layer summieren, um pro Zelle die Gesamtanzahl 
# an Tropennächten zu bekommen
tropen_naechte_karte <- terra::app(tropen_naechte, fun = "sum")
print(tropen_naechte_karte)
plot(tropen_naechte_karte)


## 3.3 Abspeichern (TIF & PNG)--------------------------------------------------

# TIF speichern
terra::writeRaster(
  tropen_naechte_karte,
  file.path(envrmt$path_maps, "tropen_naechte_karte.tif"),
  overwrite = TRUE
)


# PNG speichern
png(
  filename = file.path(envrmt$path_maps, "tropen_naechte_karte.png"),
  width = 2000, height = 1600, res = 250
)


terra::plot(
  tropen_naechte_karte,
  main = "",                                  
  plg = list(title = "Anzahl Tage", title.cex = 0.8),
  mar = c(3, 3, 4, 6)
)


title(main = "Marburg: Anzahl Tropennächte (Tmin >= 20°C), Mai-August", font.main = 2, cex.main = 1.1)


points(unique(coords_points[, c("x", "y")]), pch = 16, cex = 0.5)


dev.off()


# ------------------------------------------------------------------------------
# 4. Karte C: Mittlere Nachttemperatur
# ------------------------------------------------------------------------------

# -> anders als bei den Karten A & B wird hier keine Gruppierung braucht
# -> einen einzigen durchschnittswert über den gesamten Zeitraum

## 4.1 Durchschnitt über alle Nächte--------------------------------------------

# nicht nur die heißen (deswegen auch night_layer variable genutzt)
nacht_temp_karte <- terra::app(night_layer, fun = "mean")
print(nacht_temp_karte) 
# 15,7 bis 18,7°C mittlere Nachttemperatur (ca. 3°C spanne)
# -> nachts = UHI effekt stärker ausgeprägt als tagsüber 
# => deshalb größerer Temp.-Spreizung

plot(nacht_temp_karte)


## 4.2 Abspeichern (TIF & PNG)--------------------------------------------------

# TIF speichern
terra::writeRaster(
  nacht_temp_karte,
  file.path(envrmt$path_maps, "nacht_temp_karte.tif"),
  overwrite = TRUE
)


# PNG speichern, mit Titel + Legende + Stationspunkten
png(
  filename = file.path(envrmt$path_maps, "nacht_temp_karte.png"),
  width = 2000, height = 1600, res = 250
)


terra::plot(
  nacht_temp_karte,
  main = "",                                    # kein automatischer Titel (Kollisionsgefahr)
  plg = list(title = "Temperatur [°C]", title.cex = 0.8),
  mar = c(3, 3, 4, 6)
)

title(main = "Marburg: Mittlere Nachttemperatur, Mai-August", font.main = 2, cex.main = 1.1)


points(unique(coords_points[, c("x", "y")]), pch = 16, cex = 0.5)


dev.off()


# ------------------------------------------------------------------------------
# 5. Karte D: Anzahl heißer Stunden
# ------------------------------------------------------------------------------

## 5.1 Schwellenwert anwenden und aufsummieren----------------------------------

# >= 30°C
heisse_stunden <- hourly_tif_data >= 30

# sum
heisse_stunden_karte <- terra::app(heisse_stunden, fun = "sum")
print(heisse_stunden_karte)
plot(heisse_stunden_karte)


## 5.1 Schwellenwert anwenden und aufsummieren----------------------------------

# TIF speichern
terra::writeRaster(
  heisse_stunden_karte,
  file.path(envrmt$path_maps, "heisse_stunden_karte.tif"),
  overwrite = TRUE
)


# PNG speichern, mit Titel + Legende + Stationspunkten
png(
  filename = file.path(envrmt$path_maps, "heisse_stunden_karte.png"),
  width = 2000, height = 1600, res = 250
)


terra::plot(
  heisse_stunden_karte,
  main = "",                                    # kein automatischer Titel (Kollisionsgefahr)
  plg = list(title = "Anzahl heißer Stunden", title.cex = 0.8),
  mar = c(3, 3, 4, 6)
)


title(main = "Marburg: Anzahl heißer Stunden (Ta_200 >= 30°C), Mai-August", font.main = 2, cex.main = 1.1)


points(unique(coords_points[, c("x", "y")]), pch = 16, cex = 0.5)


dev.off()


# ------------------------------------------------------------------------------
# 6. Karte E: Wärmebelastungsindex (nachts)
# ------------------------------------------------------------------------------

# Ergänzung zu Karte B (Tropennächte):
# -> misst nicht nur "Schwelle über-/unterschritten" > also nicht nur JA/NEIN,
# sondern WIE VIEL die Nachttemperatur über 20°C lag, sum über alle Nächte!

## 6.1 Formel des Wärmebelastungsindex über alle Nächte-------------------------

# Index = Σ max(0, Tmin_Nacht − 20°C) über alle Nächte
waermebelastung_karte <- terra::app(tropical_night_stack, fun = function(x){  
  ueberschreitung <- pmax(x - 20, 0)     # pmax -> ich will überschreitung für jede einzelne nacht wissen, nicht nur EINE einzige gesamtzahl! (max gäbe nur einen wert zurück!)
    sum(ueberschreitung, na.rm = TRUE)   # alles aufsummieren, NAs ignorieren
}) # die 0 in der Formel: vergleichswert mit dem ergebnis aus "x - 20" -> wenn das negativ ist wird 0 übergeben statt Negativ-Wert! 

print(waermebelastung_karte)
plot(waermebelastung_karte)


## 6.2 Abspeichern (TIF & PNG)--------------------------------------------------

# TIF speichern
terra::writeRaster(
  waermebelastung_karte,
  file.path(envrmt$path_maps, "waermebelastung_karte.tif"),
  overwrite = TRUE
)


# PNG speichern, mit Titel + Legende + Stationspunkten
png(
  filename = file.path(envrmt$path_maps, "waermebelastung_karte.png"),
  width = 2000, height = 1600, res = 250
)


terra::plot(
  waermebelastung_karte,
  main = "",
  plg = list(title = "Index [°C-Summe]", title.cex = 0.8),   # <- hier korrigiert, innerhalb des Aufrufs  
  mar = c(3, 3, 4, 6)
)


title(main = "Marburg: Wärmebelastungsindex (Nächte, Basis 20°C), Mai-August", font.main = 2, cex.main = 1.1)


points(unique(coords_points[, c("x", "y")]), pch = 16, cex = 0.5)
dev.off()

