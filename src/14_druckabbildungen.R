# ==============================================================================
# 14_druckabbildungen.R
# Druckfertige Abbildungen für die Arbeit
# ------------------------------------------------------------------------------
# Autor:   Anton Becker
# Version: 1.0
# Datum:   15.12.2026
# Ziel:    Karten und Diagramme in einheitlichem Stil und Druckgröße erstellen
#          (Hitzeindikatoren, AoA, Differenzkarte, Modellgüte, Wichtigkeit, OOB)
# Input:   5 Karten *_karte_tuned.tif (aus 10), aoa_static_AOA.tif (aus 11),
#          differenz_karte_rf_xgb.tif (aus 12), CSVs aus 06 und 09,
#          rf_dynamic_model_tuned.rds (aus 09), predictor_stack_10m.tif (03),
#          station_coordinates_climodR.csv (aus 04)
# Output:  abb_*.png/.pdf, *_druck.pdf, stationen_nummern.csv,
#          darstellungsschwellen.csv, sessionInfo.txt
# KI:      Code weitgehend von Claude (Anthropic) geschrieben; selbst geprüft, 
#          angepasst und ausgeführt
# ==============================================================================


# ------------------------------------------------------------------------------
# 0. Setup laden & die 5 Karten einladen
# ------------------------------------------------------------------------------

source("src/00_setup_master.R")

karten_liste <- list(
  list(
    raster   = rast(file.path(envrmt$path_maps, "hitze_tage_karte_tuned.tif")),
    titel    = "Anzahl der Hitzetage",
    kurz     = "Hitzetage",
    legende  = "Tage mit T ≥ 30 °C",
    datei    = "hitze_tage"
  ),
  list(
    raster   = rast(file.path(envrmt$path_maps, "nacht_mean_temp_karte_tuned.tif")),
    titel    = "Durchschnittliche Nachttemperatur",
    kurz     = "Mittlere Nachttemperatur",
    legende  = "°C",
    datei    = "nacht_mean_temp"
  ),
  list(
    raster   = rast(file.path(envrmt$path_maps, "heisse_stunden_karte_tuned.tif")),
    titel    = "Anzahl heißer Stunden",
    kurz     = "Heiße Stunden",
    legende  = "Stunden mit T ≥ 30 °C",
    datei    = "heisse_stunden"
  ),
  list(
    raster   = rast(file.path(envrmt$path_maps, "tropen_naechte_karte_tuned.tif")),
    titel    = "Anzahl der Tropennächte",
    kurz     = "Tropennächte",
    legende  = "Nächte mit T ≥ 20 °C",
    datei    = "tropen_naechte",
    diskret  = TRUE
  ),
  list(
    raster   = rast(file.path(envrmt$path_maps, "waermebelastung_karte_tuned.tif")),
    titel    = "Kontinuierlicher Wärmebelastungsindex",
    kurz     = "Wärmebelastungsindex",
    legende  = "°C (Summe)",
    datei    = "waermebelastung",
    limits   = c(0, 8)    # Skala 0–8; nur 1 Pixel liegt darüber (max. 8,19) und kommt in die oberste Klasse
  )
)

ref    <- karten_liste[[1]]$raster
quelle <- "Hintergrund: Esri World Imagery (Esri, Maxar, Earthstar Geographics)"


# ------------------------------------------------------------------------------
# 1. Stationspunkte
# ------------------------------------------------------------------------------

# Koordinaten laden (aus 04)
stationen <- read.csv(file.path(envrmt$path_processed_stations,
                                "station_coordinates_climodR.csv"))
stationen <- unique(stationen[, c("plot", "x", "y")])

## von Nord nach Süd durchnummerieren
stationen    <- stationen[order(-stationen$y), ]
stationen$nr <- seq_len(nrow(stationen))

## Zuordnung Nummer <-> Name als Tabelle für die Arbeit speichern
write.csv(stationen[, c("nr", "plot")],
          file.path(envrmt$path_tables, "stationen_nummern.csv"),
          row.names = FALSE)

stationen <- vect(stationen, geom = c("x", "y"), crs = "EPSG:25832")
stationen <- project(stationen, crs(ref))
stationen_xy <- data.frame(crds(stationen), nr = stationen$nr)


# ------------------------------------------------------------------------------
# 2. Hintergrund (Esri World Imagery)
# ------------------------------------------------------------------------------

# nur einmal herunterladen, danach aus der Datei lesen
bg_datei <- file.path(envrmt$path_maps, "hintergrund_rgb.tif")

if (!file.exists(bg_datei)) {
  bg <- maptiles::get_tiles(ref, provider = "Esri.WorldImagery",
                            zoom = 16, crop = TRUE)
  writeRaster(bg[[1:3]], bg_datei, overwrite = TRUE, datatype = "INT1U")
}

bg_rgb  <- rast(bg_datei)
bg_farb <- bg_rgb * 0.85 + 255 * 0.15          # Satellitenbild, leicht aufgehellt (Druck)
grau    <- 0.299 * bg_rgb[[1]] + 0.587 * bg_rgb[[2]] + 0.114 * bg_rgb[[3]]
hell    <- grau * 0.5 + 255 * 0.5              # größerer Weißanteil = heller
bg_hell <- c(hell, hell, hell)


# ------------------------------------------------------------------------------
# 3. Einheitliches Theme
# ------------------------------------------------------------------------------

# gleiche Schriftgrößen, Legende und Ränder für alle Karten
theme_karte <- function(base = 9) {
  theme_void(base_size = base) +
    theme(
      plot.title            = element_text(face = "bold", size = base + 1,
                                           margin = ggplot2::margin(b = 1.5, unit = "mm")),
      legend.position       = "bottom",
      legend.title.position = "top",
      legend.title          = element_text(size = base - 1),
      legend.text           = element_text(size = base - 1.5),
      legend.key.height     = unit(2.2, "mm"),
      legend.key.width      = unit(0.6, "cm"),
      legend.margin         = ggplot2::margin(t = 1, unit = "mm"),
      panel.border          = element_rect(fill = NA, colour = "grey30",
                                           linewidth = 0.3),
      plot.background       = element_rect(fill = "white", colour = NA),
      plot.caption          = element_text(size = base - 3, colour = "grey30"),
      plot.margin           = ggplot2::margin(1.5, 1.5, 1.5, 1.5, "mm")
    )
}


# ------------------------------------------------------------------------------
# 4. Bausteine: Stationen, Maßstab, Nordpfeil
# ------------------------------------------------------------------------------

# Stationen als schwarze Punkte mit weißem Rand
stationen_ebene <- function(groesse = 1.2, legende = FALSE) {
  geom_spatvector(data = stationen, aes(shape = "Messstation"),
                  fill = "black", colour = "white", size = groesse, stroke = 0.4,
                  show.legend = legende)
}
stationen_skala <- scale_shape_manual(name = NULL, values = c(Messstation = 21))

deko_ebenen <- function(base) {
  list(
    annotation_scale(location = "bl", height = unit(1.5, "mm"),
                     width_hint = 0.35, text_cex = base / 12,
                     bar_cols = c("grey20", "white"),
                     pad_x = unit(0.25, "cm"), pad_y = unit(0.25, "cm")),
    annotation_north_arrow(location = "tr",
                           style = north_arrow_orienteering(text_size = base),
                           height = unit(1, "cm"), width = unit(0.7, "cm"))
  )
}


### ------------------------------------------------------------
### 5. Plot-Funktionen
### ------------------------------------------------------------

## a) Untersuchungsgebiet: Satellitenbild + nummerierte Stationen
plot_gebiet <- function(bg, base = 9, maxcell = 5e5,
                        titel = "Untersuchungsgebiet") {
  ggplot() +
    geom_spatraster_rgb(data = bg, maxcell = maxcell) +
    stationen_ebene(groesse = 1.6, legende = TRUE) +
    stationen_skala +
    ## Stationsnummern (nur hier), Namen siehe stationen_nummern.csv
    ggrepel::geom_text_repel(data = stationen_xy, aes(x = x, y = y, label = nr),
                             size = (base - 2) / .pt, fontface = "bold",
                             colour = "black", bg.colour = "white", bg.r = 0.2,
                             box.padding = 0.15, point.padding = 0.1,
                             min.segment.length = 0.3, segment.colour = "white",
                             segment.size = 0.3, max.overlaps = Inf, seed = 1) +
    coord_sf(expand = FALSE) +
    labs(title = titel) +
    theme_karte(base) +
    deko_ebenen(base - 1)
}

## b) Klimaindikator
plot_karte <- function(k, bg, base = 9, deko = TRUE, titel = k$titel,
                       maxcell = 5e5) {
  r <- k$raster
  
  if (isTRUE(k$diskret)) {
    r <- as.factor(round(r))
    skala <- scale_fill_brewer(palette = "YlOrRd", name = k$legende,
                               na.value = NA, na.translate = FALSE,
                               guide = guide_legend(nrow = 1,
                                                    theme = theme(legend.text.position = "bottom",
                                                                  legend.text = element_text(hjust = 0.5),
                                                                  legend.key.width = unit(1, "cm"),
                                                                  legend.key.height = unit(2.2, "mm"),
                                                                  legend.key.spacing.x = unit(0, "pt"))))
  } else {
    skala <- scale_fill_fermenter(palette = "YlOrRd", direction = 1,
                                  n.breaks = 6, name = k$legende,
                                  limits = k$limits,                                               # NULL = automatisch
                                  labels = function(x) format(x, decimal.mark = ",", trim = TRUE), # Dezimalkomma
                                  na.value = NA,
                                  guide = guide_coloursteps(show.limits = TRUE))
  }
  
  p <- ggplot() +
    geom_spatraster_rgb(data = bg, maxcell = maxcell) +
    geom_spatraster(data = r, maxcell = maxcell, alpha = 0.85) +
    skala +
    stationen_ebene(groesse = 1.2) +
    stationen_skala +
    coord_sf(expand = FALSE) +
    labs(title = titel) +
    theme_karte(base)
  
  if (deko) p <- p + deko_ebenen(base)
  p
}


# ------------------------------------------------------------------------------
# 6. Gesamtabbildung: 6 gleich große Karten (3 x 2)
# ------------------------------------------------------------------------------

# a) Gebiet           | b) Hitzetage    | c) Heiße Stunden
# d) Nachttemperatur  | e) Tropennächte | f) Index

# Tropennächte direkt vor dem Index & oben: Tag | unten: Nacht + Index
reihenfolge <- c(1, 3, 2, 4, 5)   

baue_abbildung <- function(maxcell) {
  pa <- plot_gebiet(bg_farb, base = 9, maxcell = maxcell,
                    titel = "a) Untersuchungsgebiet")
  pk <- lapply(seq_along(reihenfolge), function(i) {
    k <- karten_liste[[reihenfolge[i]]]
    plot_karte(k, bg = bg_hell, base = 9, deko = FALSE,
               titel = paste0(letters[i + 1], ") ", k$kurz), maxcell = maxcell)
  })
  wrap_plots(c(list(pa), pk), ncol = 3) +
    plot_annotation(caption = quelle,
                    theme = theme(plot.caption    = element_text(size = 7, colour = "grey30"),
                                  plot.background = element_rect(fill = "white", colour = NA))) &
    theme(legend.text      = element_text(size = 8),     # Legendenzahlen 8 pt
          legend.key.width = unit(0.8, "cm"))            # Farbskalen 4 cm lang (5 x 0,8), damit die Zahlen nicht kleben
}

## TEST (schnell, niedrige Auflösung)
abb_test <- baue_abbildung(maxcell = 5e5)
ggsave(file.path(envrmt$path_maps, "test_abbildung.pdf"), abb_test,
       width = 16, height = 22, units = "cm", device = cairo_pdf)



# ------------------------------------------------------------------------------
# 7. Gesamtabbildung in voller Auflösung (flächige Variante)
# ------------------------------------------------------------------------------

abb <- baue_abbildung(maxcell = 1e8)
ggsave(file.path(envrmt$path_maps, "abb_hitzeindikatoren.pdf"),
       abb, width = 16, height = 22, units = "cm", device = cairo_pdf)
ggsave(file.path(envrmt$path_maps, "abb_hitzeindikatoren.png"),
       abb, width = 16, height = 22, units = "cm", dpi = 600)


# ------------------------------------------------------------------------------
# 8. Einzelkarten
# ------------------------------------------------------------------------------

# je 1 Seite pro Karte
for (k in karten_liste) {
  p <- plot_karte(k, bg_hell, base = 10, maxcell = 1e8) +
    labs(caption = quelle)
  ggsave(file.path(envrmt$path_maps, paste0(k$datei, "_druck.pdf")),
         p, width = 16, height = 22, units = "cm", device = cairo_pdf)
}
  

# ------------------------------------------------------------------------------
# 9. AoA-Karte (gleicher Stil wie die Gesamtabbildung)
# ------------------------------------------------------------------------------

aoa <- rast(file.path(envrmt$path_aoa, "aoa_static_AOA.tif"))
aoa <- resample(aoa, ref, method = "near")      # exakt aufs Raster der Indexkarten

## nur "außerhalb" behalten (0 -> 1, Rest NA = durchsichtig) und als Kategorie benennen
aoa_aussen <- ifel(aoa == 0, 1, NA)
levels(aoa_aussen) <- data.frame(id = 1, klasse = "außerhalb\nder AoA")


## Schrift im PDF: Legende 8,5 pt, Maßstab/Nordpfeil 8 pt, Hintergrund-Zeile 7 pt; Legende rechts statt unten
plot_aoa <- function(base = 10, maxcell = 5e5) {
  ggplot() +
    geom_spatraster_rgb(data = bg_hell, maxcell = maxcell) +
    geom_spatraster(data = aoa_aussen, maxcell = maxcell, alpha = 0.75) +
    scale_fill_manual(values = c("außerhalb\nder AoA" = "#b2182b"),
                      na.value = NA, na.translate = FALSE, name = NULL) +
    stationen_ebene(groesse = 1.4, legende = TRUE) +
    stationen_skala +
    guides(fill = guide_legend(override.aes = list(shape = NA))) +  # kein Punkt im roten Legendenfeld
    coord_sf(expand = FALSE) +
    theme_karte(base) +
    theme(legend.position = "right",
          legend.box      = "vertical") +
    deko_ebenen(base - 2)                                            # Maßstab + Nordpfeil 8 pt
}


## Test (schnell, Karte grob – Schrift und Größe aber schon wie final)
p_aoa_test <- plot_aoa(base = 10) + labs(caption = quelle)
ggsave(file.path(envrmt$path_aoa, "test_aoa_karte_v2.png"), p_aoa_test,
       width = 10.5, height = 14, units = "cm", dpi = 300)


## final (volle Auflösung) – erst nach dem Test-OK laufen lassen
p_aoa <- plot_aoa(base = 10, maxcell = 1e8) + labs(caption = quelle)
ggsave(file.path(envrmt$path_aoa, "abb_aoa_karte_v2.png"), p_aoa,
       width = 10.5, height = 14, units = "cm", dpi = 300)
  

# ------------------------------------------------------------------------------
# 10. Differenzkarte XGBoost - RF (02.07.2025, 14 Uhr)
# ------------------------------------------------------------------------------

# gleicher Stil wie die AoA-Karte, Raster aus 12
# Code dieses Abschnitts von Claude (Anthropic) geschrieben

differenz <- rast(file.path(envrmt$path_maps, "differenz_karte_rf_xgb.tif"))
compareGeom(differenz, ref)   # TRUE = gleiches Raster wie die Indexkarten


## Legende rechts (Farbskala senkrecht), Schrift im PDF 7–9 pt
plot_differenz <- function(base = 10, maxcell = 5e5) {
  ggplot() +
    geom_spatraster_rgb(data = bg_hell, maxcell = maxcell) +
    geom_spatraster(data = differenz, maxcell = maxcell, alpha = 0.85) +
    ## zweiseitige Skala: 0 in der Mitte (weiß), blau = XGBoost kühler, rot = XGBoost wärmer
    scale_fill_fermenter(palette = "RdBu", direction = -1,
                         breaks = c(-2.5, -1.5, -0.5, 0.5, 1.5, 2.5),
                         limits = c(-3.5, 3.5),                                            # symmetrisch um 0
                         labels = function(x) format(x, decimal.mark = ",", trim = TRUE),  # Dezimalkomma
                         name = "Differenz\nXGBoost −\nRandom Forest\n(°C)",
                         na.value = NA,
                         guide = guide_coloursteps(show.limits = TRUE,
                                                   theme = theme(legend.key.height = unit(4.5, "cm"),
                                                                 legend.key.width  = unit(0.35, "cm")))) +
    stationen_ebene(groesse = 1.4, legende = TRUE) +
    stationen_skala +
    coord_sf(expand = FALSE) +
    theme_karte(base) +
    theme(legend.position = "right",
          legend.box      = "vertical") +
    deko_ebenen(base - 2)                                            # Maßstab + Nordpfeil 8 pt
}

## Test (schnell, Karte grob – Schrift und Größe wie final)
p_diff_test <- plot_differenz(base = 10) + labs(caption = quelle)
ggsave(file.path(envrmt$path_maps, "test_differenz_karte_v2.png"), p_diff_test,
       width = 10.5, height = 14, units = "cm", dpi = 300)


## Final (volle Auflösung) – erst nach dem Test-OK laufen lassen
p_diff <- plot_differenz(base = 10, maxcell = 1e8) + labs(caption = quelle)
ggsave(file.path(envrmt$path_maps, "abb_differenz_karte_v2.png"), p_diff,
       width = 10.5, height = 14, units = "cm", dpi = 300)


# ------------------------------------------------------------------------------
# 11. Diagramme zu Modellgüte und Variablenwichtigkeit
# ------------------------------------------------------------------------------

# Modellgüte: a) RMSE pro Station (LOSO-CV), b) beobachtet vs. vorhergesagt
# Variablenwichtigkeit: a) dynamisches Modell (mtry = 6), b) statisches Modell
# Daten: CSVs aus 06 und 09 (output/tables)
# Code dieses Abschnitts von Claude (Anthropic) geschrieben

komma <- function(x) format(x, decimal.mark = ",", trim = TRUE)   # Dezimalkomma auf den Achsen

theme_diagramm <- function(base = 8) {
  theme_minimal(base_size = base) +
    theme(plot.title       = element_text(face = "bold", size = base + 0.5),
          panel.grid.minor = element_blank(),
          plot.margin      = ggplot2::margin(2, 3, 2, 2, "mm"),
          plot.background  = element_rect(fill = "white", colour = NA))
}


## Stationsnamen wie in Tabelle 1 (Position = Nummer), Zuordnung zu den Kürzeln über stationen_nummern.csv
stationsnamen <- c("Wehrdaer Straße", "Geschwister-Scholl-Schule", "Vorplatz Hauptbahnhof", "Spiegelslustturm",
                   "Drehbrücke", "Firmaneiplatz", "Wilhelm-Roser-Straße", "Alter Botanischer Garten",
                   "Erwin-Piscator-Haus", "Schlossparkbühne", "Heumarkt", "Elisabeth-Blochmann-Platz",
                   "Universitätsstraße", "Liebigstraße", "Auf der Weide", "Friedrichsplatz",
                   "Georg-Gaßmann-Stadion", "Großseelheimer Straße", "Richtsberg Gesamtschule",
                   "Interkulturelle Gärten", "Am Köppel", "Marburger Straße")
nummern <- read.csv(file.path(envrmt$path_tables, "stationen_nummern.csv"))
nummern$name <- paste0(stationsnamen[nummern$nr], " (", nummern$nr, ")")


## Prädiktornamen: deutsch + Kürzel wie in Tabelle 2
praed_namen <- c(hourly_network_mean_Ta_200 = "Netzwerkmittel",
                 elevation    = "Höhe (elevation)",
                 slope        = "Hangneigung (slope)",
                 aspect_sin   = "Hangausrichtung (aspect_sin)",
                 aspect_cos   = "Hangausrichtung (aspect_cos)",
                 beb_50       = "Bebauungsdichte 50 m (beb_50)",
                 beb_100      = "Bebauungsdichte 100 m (beb_100)",
                 beb_250      = "Bebauungsdichte 250 m (beb_250)",
                 ndvi         = "NDVI",
                 versiegelung = "Versiegelung")


## a) RMSE pro Station (LOSO-CV)
loso <- merge(read.csv(file.path(envrmt$path_tables, "dynamic_Ta_200_station_validation_loso.csv")),
              nummern, by = "plot")
p_rmse <- ggplot(loso, aes(x = RMSE, y = reorder(name, RMSE))) +
  geom_col(fill = "grey35", width = 0.7) +
  scale_x_continuous(labels = komma, expand = expansion(mult = c(0, 0.05))) +
  labs(title = "a) RMSE pro Station (LOSO-CV)", x = "RMSE [°C]", y = NULL) +
  theme_diagramm() +
  theme(panel.grid.major.y = element_blank())


## b) beobachtet vs. vorhergesagt (20-%-Testdaten)
test <- read.csv(file.path(envrmt$path_tables, "dynamic_Ta_200_test_predictions_tuned.csv"))
grenzen <- range(c(test$Ta_200, test$pred_Ta_200))
p_scatter <- ggplot(test, aes(x = Ta_200, y = pred_Ta_200)) +
  geom_point(alpha = 0.15, size = 0.4, shape = 16) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", colour = "red", linewidth = 0.5) +  # 1:1-Linie
  coord_equal(xlim = grenzen, ylim = grenzen) +
  scale_x_continuous(labels = komma) +
  scale_y_continuous(labels = komma) +
  labs(title = "b) Testdaten (80/20)",
       x = "Beobachtete Lufttemperatur [°C]", y = "Vorhergesagte Lufttemperatur [°C]") +
  theme_diagramm()


## Variablenwichtigkeit (Balken + Wert am Balken, damit auch kleine Werte lesbar sind)
plot_wichtigkeit <- function(datei, titel) {
  d <- read.csv(file.path(envrmt$path_tables, datei))
  d$name <- praed_namen[d$predictor]
  ggplot(d, aes(x = Overall, y = reorder(name, Overall))) +
    geom_col(fill = "grey35", width = 0.7) +
    geom_text(aes(label = komma(round(Overall, 1))), hjust = -0.15, size = 6.5 / .pt) +
    scale_x_continuous(limits = c(0, 100), breaks = seq(0, 100, 25),
                       expand = expansion(mult = c(0, 0.1))) +
    coord_cartesian(clip = "off") +                       # Wert "100" am längsten Balken nicht abschneiden
    labs(title = titel, x = "Wichtigkeit (skaliert 0–100)", y = NULL) +
    theme_diagramm() +
    theme(panel.grid.major.y = element_blank())
}

p_vi_dyn  <- plot_wichtigkeit("dynamic_Ta_200_variable_importance_tuned.csv", "a) Dynamisches Modell (mtry = 6)")
p_vi_stat <- plot_wichtigkeit("static_Ta_200_variable_importance.csv",        "b) Statisches Modell")


abb_guete <- p_rmse + p_scatter + plot_layout(widths = c(1, 1.5))   # Streudiagramm breiter, damit es die Höhe füllt                                    # nebeneinander
abb_wichtigkeit <- (p_vi_dyn / p_vi_stat) + plot_layout(axes = "collect")   # untereinander, x-Achse nur einmal


## speichern (PNG für die Arbeit, PDF als Vektor-Version)
ggsave(file.path(envrmt$path_figures, "abb_modellguete.png"), abb_guete,
       width = 16, height = 9, units = "cm", dpi = 600)
ggsave(file.path(envrmt$path_figures, "abb_modellguete.pdf"), abb_guete,
       width = 16, height = 9, units = "cm", device = cairo_pdf)
ggsave(file.path(envrmt$path_figures, "abb_variablenwichtigkeit.png"), abb_wichtigkeit,
       width = 16, height = 11, units = "cm", dpi = 600)
ggsave(file.path(envrmt$path_figures, "abb_variablenwichtigkeit.pdf"), abb_wichtigkeit,
       width = 16, height = 11, units = "cm", device = cairo_pdf)


# ------------------------------------------------------------------------------
# 12. Anhang: OOB-Fehler über die Anzahl der Bäume
# ------------------------------------------------------------------------------

# zeigt, dass 500 Bäume (Standardwert) ausreichen; kein Neutraining, nutzt das
# gespeicherte Modell aus 09 sowie komma() und theme_diagramm() 

rf_tuned <- readRDS(file.path(envrmt$path_models, "rf_dynamic_model_tuned.rds"))
oob <- data.frame(baeume = seq_along(rf_tuned$finalModel$mse),
                  rmse   = sqrt(rf_tuned$finalModel$mse))     # OOB-Fehler je Baumanzahl, Wurzel -> RMSE in °C


p_ntree <- ggplot(oob, aes(x = baeume, y = rmse)) +
  geom_line(linewidth = 0.4) +
  scale_y_continuous(labels = komma) +
  labs(x = "Anzahl der Bäume", y = "OOB-RMSE [°C]") +
  theme_diagramm()


ggsave(file.path(envrmt$path_figures, "abb_anhang_ntree.png"), p_ntree,
       width = 16, height = 6, units = "cm", dpi = 600)
ggsave(file.path(envrmt$path_figures, "abb_anhang_ntree.pdf"), p_ntree,
       width = 16, height = 6, units = "cm", device = cairo_pdf)


# ------------------------------------------------------------------------------
# 13. Gesamtabbildung mit Darstellungsschwellen (Variante in der Arbeit)
# ------------------------------------------------------------------------------

# Werte unter der Schwelle werden durchsichtig, das graue Satellitenbild bleibt
# dort sichtbar

# Darstellungsschwellen (rein kartografisch, Werte darunter werden transparent)
schwellen <- c(hitze_tage = 10, nacht_mean_temp = 15.5, heisse_stunden = 50,
               tropen_naechte = 1, waermebelastung = 0.01)   # Index: nur "keine Tropennacht" (= 0) ausblenden


# Dokumentation: was wird ausgeblendet? (Siedlung soll sichtbar bleiben)
versiegelung <- resample(rast(file.path(envrmt$path_predictors_stack,
                                        "predictor_stack_10m.tif"))[["versiegelung"]], ref)

schwellen_doku <- do.call(rbind, lapply(karten_liste, function(k) {
  v <- as.data.frame(c(k$raster, versiegelung), na.rm = TRUE)
  names(v) <- c("wert", "versiegelung")
  aus <- v$wert < schwellen[[k$datei]]
  data.frame(index              = k$kurz,
             schwelle           = schwellen[[k$datei]],
             ausgeblendet_pct   = round(100 * mean(aus), 1),                          # Anteil Fläche transparent
             davon_unbebaut_pct = round(100 * mean(v$versiegelung[aus] < 10), 1),     # davon unbebaut (< 10 % versiegelt)
             bebaut_ausgebl_pct = round(100 * mean(aus[v$versiegelung >= 50]), 1))    # Siedlung (>= 50 %) transparent
}))

print(schwellen_doku, row.names = FALSE)
write.csv(schwellen_doku, file.path(envrmt$path_tables, "darstellungsschwellen.csv"), row.names = FALSE)


# Kopie der Kartenliste mit ausgeblendeten Werten (Original wird gesichert)
karten_liste_flaechig <- karten_liste
karten_liste <- lapply(karten_liste, function(k) {
  r <- k$raster
  r[r < schwellen[[k$datei]]] <- NA
  k$raster <- r
  k
})


# Test (schnell) + finale Version
abb_grau_test <- baue_abbildung(maxcell = 5e5)
ggsave(file.path(envrmt$path_maps, "test_abbildung_grau_v2.png"), abb_grau_test,
       width = 15, height = 21, units = "cm", dpi = 300)


# Final (volle Auflösung) – erst nach dem Test-OK laufen lassen
abb_grau <- baue_abbildung(maxcell = 1e8)
ggsave(file.path(envrmt$path_maps, "abb_hitzeindikatoren_grau_v2.png"),
       abb_grau, width = 15, height = 21, units = "cm", dpi = 300)


# Original-Kartenliste wiederherstellen
karten_liste <- karten_liste_flaechig


# ------------------------------------------------------------------------------
# 14. Paketversionen dokumentieren (sessionInfo)
# ------------------------------------------------------------------------------

# Paketversionen für Reproduzierbarkeit dokumentieren
writeLines(capture.output(sessionInfo()), file.path(rootDir, "sessionInfo.txt"))
