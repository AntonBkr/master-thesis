# ==============================================================================
# 03_predictor_stack_creation.R
# Prädiktor-Stack erstellen 
# ------------------------------------------------------------------------------
# Autor:   Anton Becker
# Version: 1.0
# Datum:   15.12.2026
# Ziel:    Alle Prädiktoren zu einem Stack zusammenführen und prüfen
# Input:   Prädiktor-Raster aus Skript 02
# Output:  predictor_stack_10m.tif, predictor_stack_10m_summary.csv,
#          predictor_stack_10m_quicklook.png 
# KI:      Code selbst geschrieben, mit Claude (Anthropic) überarbeitet
# ==============================================================================


# ------------------------------------------------------------------------------
# 0. Setup laden
# ------------------------------------------------------------------------------

source("src/00_setup_master.R")


# ------------------------------------------------------------------------------
# 1. generelle Pfade
# ------------------------------------------------------------------------------

predictor_dir <- "data/processed/predictors"

out_dir <- "data/processed/predictors_stack"
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

out_stack_path <- file.path(out_dir, "predictor_stack_10m.tif")
out_summary_path <- file.path(out_dir, "predictor_stack_10m_summary.csv")
out_quicklook_path <- file.path(out_dir, "predictor_stack_10m_quicklook.png")


# ------------------------------------------------------------------------------
# 2. konkrete Pfade der Prädiktor-Raster definieren
# ------------------------------------------------------------------------------

pred_files <- c(
  elevation    = file.path(predictor_dir, "hoehe.tif"),
  slope        = file.path(predictor_dir, "slope.tif"),
  aspect_sin   = file.path(predictor_dir, "aspect_sin.tif"),
  aspect_cos   = file.path(predictor_dir, "aspect_cos.tif"),
  versiegelung = file.path(predictor_dir, "versiegelung.tif"),
  dist_lahn    = file.path(predictor_dir, "distanz_lahn.tif"), # wird nicht verwendet
  beb_50       = file.path(predictor_dir, "bebauungsdichte_50m.tif"),
  beb_100      = file.path(predictor_dir, "bebauungsdichte_100m.tif"),
  beb_250      = file.path(predictor_dir, "bebauungsdichte_250m.tif"),
  ndvi         = file.path(predictor_dir, "ndvi_10m.tif")
)


# ------------------------------------------------------------------------------
# 3. Predictor-Raster laden und Stack bauen
# ------------------------------------------------------------------------------

pred_stack <- rast(pred_files) # Einladen

names(pred_stack) <- names(pred_files) # Namen anpassen

print(pred_stack) # gegenchecken


# ------------------------------------------------------------------------------
# 4. Geometriecheck
# ------------------------------------------------------------------------------

# Prüft, ob alle Raster gleiche Auflösung, Extent, CRS und Zellposition haben
# hier vergleiche ich: Layer 1 gegen alle anderen Layer
geom_ok <- compareGeom(
  pred_stack[[1]],
  pred_stack[[2:nlyr(pred_stack)]],
  stopOnError = FALSE
)

if (!isTRUE(geom_ok)) {
  stop("Geometriecheck fehlgeschlagen. Mindestens ein Raster passt nicht zum Stack.")
}

message("Geometriecheck erfolgreich: Alle Raster passen zusammen.")


# ------------------------------------------------------------------------------
# 5. Wertebereiche berechnen (Überprüfung, ob Werte plausibel sind!)
# ------------------------------------------------------------------------------

# Die gesamte Werte-Range berechnen
range_stats <- global(pred_stack, range, na.rm = TRUE)

# Zusammenfassung ausgeben als Tabelle
summary_tbl <- tibble(
  predictor = names(pred_stack),
  min = range_stats[, 1],
  max = range_stats[, 2]
)

print(summary_tbl)


# ------------------------------------------------------------------------------
# 6. NA-Werte berechnen
# ------------------------------------------------------------------------------

# Check: Haben einzelne Layer viele fehlende Werte (NA)?
na_counts <- global(is.na(pred_stack), "sum")

summary_tbl <- summary_tbl %>%
  mutate(
    na_cells = as.numeric(na_counts[, 1]),
    total_cells = ncell(pred_stack),
    na_percent = round((na_cells / total_cells) * 100, 3)
  )

print(summary_tbl)


# ------------------------------------------------------------------------------
# 7. Abspeichern
# ------------------------------------------------------------------------------

# Zusammenfassung abspeichern 
write_csv(summary_tbl, out_summary_path) 
 
# Prädiktor-Stack abspeichern
writeRaster(
  pred_stack,
  out_stack_path,
  overwrite = TRUE
)

# Quickplot abspeichern
png(
  filename = out_quicklook_path,
  width = 1800,
  height = 1200,
  res = 150
)

# Plot in PNG abspeichern
plot(pred_stack)

dev.off()
