# ==============================================================================
# 06_static_model.R
# Statisches Random-Forest-Modell (RF)
# ------------------------------------------------------------------------------
# Autor:   Anton Becker
# Version: 1.0
# Datum:   15.12.2026
# Ziel:    RF-Modell nur mit räumlichen Prädiktoren trainieren (LOSO-CV),
#          validieren und als Karte vorhersagen; getuntes Modell für die AOA
# Input:   final_hourly.csv (aus 05), predictor_stack_10m.tif (aus 03)
# Output:  final_hourly_clean.csv, rf_static_model.rds,
#          rf_static_model_tuned_for_AOA.rds, static_Ta_200_*.csv/.png,
#          static_Ta_200_prediction_map.tif/.png
# KI:      Code selbst geschrieben, mit Claude (Anthropic) überarbeitet
# ==============================================================================


# ------------------------------------------------------------------------------
# 0. Setup laden
# ------------------------------------------------------------------------------

source("src/00_setup_master.R")


# ------------------------------------------------------------------------------
# 1. Model data einladen und Werte checken!
# ------------------------------------------------------------------------------

# Pfad der final_hourly.csv-Datei (05) festlegen
model_data_path <- file.path(
  rootDir,
  "climodR",
  "output",
  "tfinal",
  "final_hourly.csv"
)

# Stations-CSV einladen
final_hourly <- readr::read_csv(model_data_path, show_col_types = FALSE)

# Wertecheck:

# a) pro Station: wie oft ist Ta_200 exakt gleich RH? 
station_check <- final_hourly %>%
  dplyr::group_by(plot) %>%
  dplyr::summarise(
    n_stunden = dplyr::n(),
    n_gleich = sum(Ta_200 == RH),
    anteil_gleich = round(n_gleich / n_stunden, 2)
  ) %>%
  dplyr::arrange(dplyr::desc(anteil_gleich))

print(station_check) 
# -> RichtsbergGesamtschule hat exakt die gleichen Temp. und RH werte! 

# b) Unplausible RH-Werte direkt anzeigen (RH sollte 0-100% sein)
print(final_hourly %>% dplyr::filter(RH < 0 | RH > 100)) 
# -> GrossseelheimerStr: 2 fehler-code zeilen (-0.1 TA/ 128 RH) -> muss raus!


# ------------------------------------------------------------------------------
# 2. Bereinigung & abspeichern
# ------------------------------------------------------------------------------

# TA bzw RH nach sinnvollen wertebereichen filtern (Ausreißer rauslöschen)
# RH erst dann komplett rausnehmen
final_hourly_clean <- final_hourly %>%
  dplyr::filter(!(RH < 0 | RH > 100)) %>%  
  dplyr::select(-RH)  

cat("entfernt:", nrow(final_hourly) - nrow(final_hourly_clean), "\n") 
# 2 wurden entfernt (siehe oben!)


# Pfad für "cleane" CSV-Datei
clean_path <- file.path(
  rootDir,
  "climodR",
  "output",
  "tfinal",
  "final_hourly_clean.csv"
)

readr::write_csv(final_hourly_clean, clean_path)


# ------------------------------------------------------------------------------
# 3. Modell Datensatz vorbereiten + räumliche CV-Folds
# ------------------------------------------------------------------------------

# statische Prädiktoren
predictor_names <- c(
  "elevation", "slope", "aspect_cos", "aspect_sin",
  "beb_50", "beb_100", "beb_250", "ndvi", "versiegelung"
)  # dist_lahn bewusst nicht verwendet (siehe Methodik)


# nur für die MOdellierung relevanten Daten auswählen
model_data_static <- final_hourly_clean %>%
  dplyr::select(plot, datetime, Ta_200, dplyr::all_of(predictor_names)) %>%
  tidyr::drop_na()


# seed (für Reproduzierbarkeit)
set.seed(707)


# 80/20 split in Trainings- und Testdaten! (Teilt die Stunden!)
partition_indexes <- caret::createDataPartition(
  model_data_static$plot,
  times = 1,
  p = 0.8, # pro Station kommen 80% der stunden ins training, 20 in test 
  # Split ist zufällig pro Station, nicht räumlich 
  # -> jede Station ist in beiden Teilen  
  # -> Analss für LOSO
  list = FALSE
)

# Daten trennen nach den Partition-Indexes
trainingDat <- model_data_static[partition_indexes, ]
testingDat  <- model_data_static[-partition_indexes, ]


# Anzahl der Reihen in Training- und Testing-Datensatz anzeigen
cat("for training:", nrow(trainingDat), "& for testing:", nrow(testingDat))


# Räumliche CV-Folds: Leave-One-Station-Out LOSO!
# damit wird sichergestellt, dass eine Station nicht gleichzeitig in Training
# und Validierung landet!
n_stations <- dplyr::n_distinct(trainingDat$plot) # = 22 Stationen

# Funktion (CreateSpacetimeFolds()) teilt die Daten in 22 Gruppen 
  # -> eine pro Station
  # -> Zeilen werden so nicht einfach wild gemischt 
  # -> baut also die 22 fairen Testgruppen
fold <- CAST::CreateSpacetimeFolds( # Teilt die Stationen
  trainingDat,
  spacevar = "plot",
  k = n_stations # 22 stations!
)


# ------------------------------------------------------------------------------
# 4. Random-Forest-Modell trainieren (static)
# ------------------------------------------------------------------------------

# keine normale "zufalls Cross-Validation" 
# -> verhindert, dass Zeilen derselben Station in Training UND Testing landen
# -> sonst overfitting gefahr!
ctrl <- caret::trainControl( 
  method = "cv",
  index = fold$index,  # 22 Gruppen benutzt für Teilung, statt zufällig 
  savePredictions = "final"
)

# Modelltraining / Modellierung
rf_model_static <- caret::train(
  x = trainingDat[, predictor_names], # Predictors = static predictors
  y = trainingDat$Ta_200, # zielvariable = Ta_200
  method = "rf", # = Random Forest
  # mtry = wie viele der 9  Predictoren pro Split zufällig zur Auswsahl stehen
  tuneGrid = expand.grid(mtry = 3), 
  trControl = ctrl, # nutzt oben definierten folds
  metric = "RMSE",
  importance = TRUE
)

# Ergebnisse des Models ausgeben
print(rf_model_static)
# RMSE     6.280871
# MAE      4.967469

# Rsquared NaN: bei Leave-One-Station-Out sind alle Predictor-Werte 
# einer rausgehaltenen Station identisch 
  # -> Modell sagt für alle ihre ~2.900 Stunden denselben Wert voraus
    # -> keine Varianz in der Vorhersage 
      # -> R² mathematisch nicht berechenbar


# Static Modell Abspeichern
saveRDS(
  rf_model_static,
  file.path(envrmt$path_models, "rf_static_model.rds")
)


# ------------------------------------------------------------------------------
# 5. Testdaten vorhersagen + RMSE pro Station berechnen
# ------------------------------------------------------------------------------

# Vorhersage auf Testdaten (die 20%, die nie im Training waren)
testingDat$pred_Ta_200 <- predict(
  rf_model_static,
  newdata = testingDat[, predictor_names]
)


# Residuen berechnen (für RMSE/MAE berechnung benötigt)
testingDat$residual <- testingDat$Ta_200 - testingDat$pred_Ta_200


# RMSE/MAE pro Station berechnen (= Validierung!)
station_validation_static <- testingDat %>%
  dplyr::group_by(plot) %>%
  dplyr::summarise(
    n = dplyr::n(),
    RMSE = sqrt(mean(residual^2)), # nach formel berechnet
    MAE = mean(abs(residual)), # nach formel berechnet
    .groups = "drop" # rest verwerdfen
  ) %>%
  dplyr::arrange(dplyr::desc(RMSE)) # sortieren

print(station_validation_static)
plot(station_validation_static)


# ------------------------------------------------------------------------------
# 6. Plot: RMSE pro Station plotten (static-Modell)
# ------------------------------------------------------------------------------

# Balkendiagramm bauen: eine Station pro Balken, sortiert nach RMSE
station_rmse_static_plot <- ggplot2::ggplot(
  station_validation_static,
  ggplot2::aes(
    x = reorder(plot, RMSE),  # Stationen nach RMSE sortiert
    y = RMSE
  )
) +
  ggplot2::geom_col() +   # Balkendiagramm
  ggplot2::coord_flip() + # horizontal, damit Stationsnamen lesbar bleiben
  ggplot2::labs(
    title = "RMSE pro Station",
    subtitle = "Statisches Modell (nur räumliche Predictoren)",  
    # subtitle = wichtig fuer den spaeteren Vergleich!
    x = "Station",
    y = "RMSE [°C]"
  ) +
  ggplot2::theme_minimal()

print(station_rmse_static_plot) 
# GrossseelheimerStr höchster RMSE > wegen Sensorausfall Ende Juli 
# > Testdaten dadurch nicht übers Zeitraum verteilt!


# Validierung Abspeichern
readr::write_csv(
  station_validation_static,
  file.path(envrmt$path_tables, "static_Ta_200_station_validation.csv")
)

ggplot2::ggsave(
  filename = file.path(envrmt$path_figures, "static_Ta_200_station_rmse.png"),
  plot = station_rmse_static_plot,
  width = 8,
  height = 6,
  dpi = 300
)


# ------------------------------------------------------------------------------
# 7. Variable Importance
# ------------------------------------------------------------------------------

varimp_static <- caret::varImp(rf_model_static)


print(varimp_static)   # Tabelle: Predictor + Wichtigkeit (0-100 skaliert)


# prework für plotten
varimp_static_df <- varimp_static$importance


# Predictor-Namen als eigene Spalte
varimp_static_df$predictor <- rownames(varimp_static_df)


# plotten
varimp_static_plot <- ggplot2::ggplot(
  varimp_static_df,
  ggplot2::aes(
    x = reorder(predictor, Overall),  # nach Wichtigkeit sortiert
    y = Overall
  )
) +
  ggplot2::geom_col() +
  ggplot2::coord_flip() +
  ggplot2::labs(
    title = "Variable Importance",
    subtitle = "Statisches Modell (nur räumliche Predictoren)",
    x = "Predictor",
    y = "Importance (0-100%)"
  ) +
  ggplot2::theme_minimal()


print(varimp_static_plot)


# Abspeichern
readr::write_csv(varimp_static_df, file.path(envrmt$path_tables, "static_Ta_200_variable_importance.csv"))
ggplot2::ggsave(file.path(envrmt$path_figures, "static_Ta_200_variable_importance.png"), varimp_static_plot, width = 8, height = 6, dpi = 300)


# ------------------------------------------------------------------------------
# 8. Korrelationsmatrix der Predictoren (nachträglicher Check)
# ------------------------------------------------------------------------------

# Korrelationsmatrix berechnen aus statischen Modell
cor_matrix <- cor(model_data_static[, predictor_names], use = "complete.obs")
print(round(cor_matrix, 2))


# PNG-Datei öffnen -> alles, was jetzt geplottet wird, landet in der Datei
png(
  filename = file.path(envrmt$path_figures, "static_predictor_correlation_matrix.png"),
  width = 1600, height = 1600, res = 200
)

# Korrelationsmatrix innerhalb PNG-Datei plotten 
corrplot::corrplot(
  cor_matrix,
  method = "color",        # farbige Kacheln statt Kreise/Zahlen pur
  type = "upper",          # nur obere Hälfte zeigen 
  addCoef.col = "black",   # Korrelationswerte zusätzlich als Zahl einblenden
  tl.col = "black",        # Textfarbe der Predictor-Namen
  tl.srt = 45,             # Namen schräg drehen, damit sie nicht überlappen
  number.cex = 0.7,        # Schriftgröße der Zahlen
  col = colorRampPalette(c("steelblue", "white", "firebrick"))(200)
  # blau=negativ, rot=positiv
)

# Datei schließen
dev.off()  


# ------------------------------------------------------------------------------
# 9. finale Karte: vorhersage auf pred-stack
# ------------------------------------------------------------------------------

# Prädiktor-stack einladen 
pred_stack <- terra::rast(
  file.path(envrmt$path_predictors_stack, "predictor_stack_10m.tif")
)

# Nur die benötigten Layer auswählen (in der richtigen Reihenfolge)
map_predictors_static <- pred_stack[[predictor_names]]
print(names(map_predictors_static))


# Output-Pfad der modellierten Karte (statisches Modell) festlegen
out_map_path <- file.path(
  envrmt$path_maps,
  "static_Ta_200_prediction_map.tif"
)

# Modellierung/Vorhersage auf ganzes raster (Raster Stack)
pred_map_static <- terra::predict(
  map_predictors_static,      # die 9 Raster-Layer als Input
  rf_model_static,            # das eben trainierte RF-Modell
  fun = function(model, data) {
    # caret-modelle brauchen data.frame, kein SpatRaster format
    predict(model, newdata = as.data.frame(data))  
  },
  filename = out_map_path,
  overwrite = TRUE,
  # Zellen mit NA-Predictor (z.B. ausserhalb der Stadtgrenze) bleiben NA
  na.rm = TRUE
)


# Plotten und abspeichern
png(
  filename = file.path(envrmt$path_maps, "static_Ta_200_prediction_map.png"),
  width = 2000, height = 1600, res = 250
)

terra::plot(
  pred_map_static,
  main = "",
  plg = list(title = "Ta_200 [°C]", title.cex = 0.8),
  mar = c(3, 3, 4, 6)
)

title(main = "Marburg: vorhergesagte Ta_200 (statisches Modell)", font.main = 2, cex.main = 1.1)

points(unique(final_hourly_clean[, c("x", "y")]), pch = 16, cex = 0.5)

dev.off()

# -> Karte zeigt räumliches GRUNDMUSTER (wo ist es tendenziell Wärmer/Kälter!)
# -> keine zeitliche komponente in modell bzw modellierung eingebaut! 


# Testdatensatz abspeichern (testingDat$residual) 
readr::write_csv(testingDat, file.path(envrmt$path_tables, "static_Ta_200_test_predictions.csv"))


# ------------------------------------------------------------------------------
# 10. Observed vs. Predicted Plot (static-Modell)
# ------------------------------------------------------------------------------

# Residuals plotten
obs_pred_static_plot <- ggplot2::ggplot(
  testingDat,
  ggplot2::aes(x = Ta_200, y = pred_Ta_200) # x = beobachtet, y = vorhergesagt
) +
  ggplot2::geom_point(alpha = 0.3) +             
  ggplot2::geom_abline(        # gestrichelte 1:1-Linie = "perfekte Vorhersage"
    slope = 1, intercept = 0, linetype = "dashed", color = "red"
  ) +
  ggplot2::labs(
    title = "Observed vs. Predicted Ta_200",
    subtitle = "Statisches Modell (nur räumliche Predictoren)",
    x = "Beobachtete Ta_200 [°C]",
    y = "Vorhergesagte Ta_200 [°C]"
  ) +
  ggplot2::theme_minimal()

print(obs_pred_static_plot)

ggplot2::ggsave(
  file.path(envrmt$path_figures, "static_Ta_200_observed_vs_predicted.png"),
  obs_pred_static_plot, width = 7, height = 6, dpi = 300
)


# ------------------------------------------------------------------------------
# 11. getuntes statisches RF modell (nur für AOA!)
# ------------------------------------------------------------------------------

# für Reproduzierbarkeit wieder
set.seed(625)

# gleiches Trainieren wie oben, jedoch mit 'mtry = 1:9' als tuning-Parameter
rf_model_static_tuned <- caret::train(
  x = trainingDat[, predictor_names],
  y = trainingDat$Ta_200,
  method = "rf",
  tuneGrid = expand.grid(mtry = 1:9),
  trControl = ctrl,
  metric = "RMSE",
  importance = TRUE
)
print(rf_model_static_tuned)


# bester mtry-wert
rf_model_static_tuned$bestTune # bester mtry wert = 2


# Ergebnisse aller getesteten mtry Werte
rf_model_static_tuned$results


# speichern
saveRDS(
  rf_model_static_tuned,
  file.path(
    envrmt$path_models,
    "rf_static_model_tuned_for_AOA.rds"
  )
)

# -> mtry 2 knapp am besten (RMSE 6.2811) is aber 
# praktisch gleich wie mtry 3 (6.2812)

