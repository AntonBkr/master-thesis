# ==============================================================================
# 11_aoa_analysis.R
# Korrelation mit dem Netzwerkmittel und Area of Applicability (AoA)
# ------------------------------------------------------------------------------
# Autor:   Anton Becker
# Version: 1.0
# Datum:   15.12.2026
# Ziel:    Korrelation zwischen Ta_200 und stündlichem Netzwerkmittel prüfen;
#          Area of Applicability (AoA) mit dem statischen Modell berechnen
#          (Anteil und Fläche innerhalb/außerhalb)
# Input:   final_hourly_clean.csv (aus 06), predictor_stack_10m.tif (aus 03),
#          rf_static_model_tuned_for_AOA.rds (aus 06)
# Output:  aoa_static_AOA und aoa_static_DI (je .tif + .png)
# KI:      Code selbst geschrieben, mit Claude (Anthropic) überarbeitet
# ==============================================================================


# ------------------------------------------------------------------------------
# 0. Setup laden
# ------------------------------------------------------------------------------

source("src/00_setup_master.R")


# ------------------------------------------------------------------------------
# 1. Korrelation zwischen Ta_200 und hourly_network_mean_Ta_200
# ------------------------------------------------------------------------------

# -> prüft, warum das Netzwerkmittel in der Variable Importance so dominiert

# finalen datensatz einladen
final_hourly_path <- file.path(
  rootDir, "climodR", "output", "tfinal", "final_hourly_clean.csv"
)

final_hourly_clean <- readr::read_csv(final_hourly_path, show_col_types = FALSE)

# hourly_network_mean berechnen & pro std gruppieren!
hourly_context <- final_hourly_clean %>%
  dplyr::group_by(datetime) %>%
  dplyr::summarise(
    hourly_network_mean_Ta_200 = mean(Ta_200, na.rm = TRUE),
    n_stations = dplyr::n_distinct(plot),
    .groups = "drop"
  )

# finales zusammenfügen 
model_data_dynamic <- dplyr::left_join(final_hourly_clean, hourly_context, by = "datetime") %>%
  tidyr::drop_na()


# corr berechnen!
cor(model_data_dynamic$Ta_200, model_data_dynamic$hourly_network_mean_Ta_200)

# > 0.9687229 
  # > sind fast perfekt linear zusammenhängend (fast 1)
  # > bei so hoher korr., bevorzugt das modell diesen predictor stark 
  # > erklärt fast gesamte Varianz von Ta200
    # > deswegen dominiert es so in var_imp !


# ------------------------------------------------------------------------------
# 2. Area of Applicability (AoA) berechnen
# ------------------------------------------------------------------------------

## 2.1 Modell und Prädiktoren-Stack einladen------------------------------------

# STATIC modell laden
static_model_path <- file.path(envrmt$path_models, "rf_static_model_tuned_for_AOA.rds")
static_model <- readRDS(static_model_path)
static_model

# 10m pred stack laden
pred_stack_path <- file.path(envrmt$path_predictors_stack, "predictor_stack_10m.tif")
pred_stack <- rast(pred_stack_path)
plot(pred_stack)


## 2.2 AoA berechnen------------------------------------------------------------

aoa_final <- CAST::aoa(
  newdata = pred_stack,   
  model   = static_model)

print(aoa_final)
# alles > 0,78 = außerhalb (alles darunter = innerhalb)

# Predictor Weights:
#  elevation    slope aspect_cos aspect_sin   beb_50  beb_100  beb_250     ndvi versiegelung
#   17.36687 12.86626   19.06830   21.05280 16.85393 20.73753 15.85186 18.91836     17.77877

# DI und AOA plot
terra::plot(aoa_final$DI)
terra::plot(aoa_final$AOA)


## 2.3 Flächenanteile berechnen (innerhalb/außerhalb)---------------------------

# Häufigkeiten der Klassen 0 und 1 zählen
freq_tab <- terra::freq(aoa_final$AOA)
freq_tab

# Flächenanteile in % berechnen
freq_tab$prozent <- round(100 * freq_tab$count / sum(freq_tab$count), 1)
freq_tab
# > 90,2% = 1 (innerhalb der AOA)
# >  9,8% = 0 (außerhalb)


# tatsächliche Fläche in km² (bei 10m auflösung = 100 m² pro Pixel)
freq_tab$flaeche_km2 <- round(freq_tab$count * 100 / 1e6, 2)
freq_tab
# > 20.48 km² = 1
# >  2.23 km² = 0


## 2.4 AoA und DI abspeichern (TIF & PNG)---------------------------------------

terra::writeRaster(aoa_final$AOA, file.path(envrmt$path_aoa, "aoa_static_AOA.tif"), overwrite = TRUE)
terra::writeRaster(aoa_final$DI,  file.path(envrmt$path_aoa, "aoa_static_DI.tif"),  overwrite = TRUE)


png(file.path(envrmt$path_aoa, "aoa_static_AOA.png"),
    width = 1600, height = 2000, res = 200)
terra::plot(aoa_final$AOA, main = "Area of Applicability (statisches Modell)")
dev.off()

png(file.path(envrmt$path_aoa, "aoa_static_DI.png"),
    width = 1600, height = 2000, res = 200)
terra::plot(aoa_final$DI, main = "Dissimilarity Index (statisches Modell)")
dev.off()

## Interpretation: 
# Die AoA zeigt, wo das Modell anwendbar ist! Nämlich dort, wo die Prädiktoren 
# (Höhe, Bebauung, Vegetation) den 22 Stationen ähneln. 
# Außerhalb sind die Vorhersagen unsicher
