# Schritt 5: Modelle (lineares Modell und Random Forest)
#
# Je Auswertungsgruppe und Punktdichtestufe werden vier Modelle gerechnet:
# LM und RF, jeweils einmal kreuzvalidiert (LOOCV) und einmal ohne
# Kreuzvalidierung. Der Vergleich beider Werte macht die Ueberanpassung
# sichtbar.
#
# Die Zielgroessen sind rechtsschief und werden log1p-transformiert. Alle
# Guetemasse werden mit expm1() auf die Originalskala zurueckgerechnet.
#
# Output: Ergebnisse/Modellergebnisse.csv   alle Gruppen und Stufen
#         Ergebnisse/Modelle/*.rds          nur Stufe "voll", fuer Skript 6 und 8

library(dplyr)
library(caret)
library(randomForest)

set.seed(42)
dir.create("Ergebnisse/Modelle", recursive = TRUE, showWarnings = FALSE)

train_NRWTH     <- readRDS("Ergebnisse/train_NRWTH_stufen.rds")
train_sol_50130 <- readRDS("Ergebnisse/train_solling_50_130_stufen.rds")
train_sol_ab50  <- readRDS("Ergebnisse/train_solling_ab50_stufen.rds")

konfig <- list(
  list(gruppe = "NRW_TH_gepoolt", daten = train_NRWTH,     ziel = "DG_Strauchschicht", bundesland = NA),
  list(gruppe = "NRW",            daten = train_NRWTH,     ziel = "DG_Strauchschicht", bundesland = "NRW"),
  list(gruppe = "Thueringen",     daten = train_NRWTH,     ziel = "DG_Strauchschicht", bundesland = "TH"),
  list(gruppe = "Solling_50_130", daten = train_sol_50130, ziel = "n_hk05_13_ha",      bundesland = NA),
  list(gruppe = "Solling_ab50",   daten = train_sol_ab50,  ziel = "n_ab_50_ha",        bundesland = NA)
)


praed_lm <- c("nrd_50_130", "nrd_130_500")

# Alle Strukturmetriken ausser den drei Schirmmaßen. 
praed_rf <- c("dichte_0_50", "dichte_50_130", "dichte_130_500", "punktdichte",
              "cv_z", "sd_z", "h50", "h90", "h95",
              "anteil_multiple_return",
              "nrd_50_130", "nrd_130_500")

# Standard fuer Regression ist p/3. Explizit gesetzt, damit caret bei LOOCV
# nicht tunt und beide Modelle identisch spezifiziert sind.
rf_grid <- data.frame(mtry = floor(length(praed_rf) / 3))


# --- Modellierung einer Gruppe und Stufe ---

modelliere <- function(df, ziel, gruppe, stufe) {
  df <- df |> mutate(y = log1p(.data[[ziel]]))
  beob <- df[[ziel]]

  ctrl_cv   <- trainControl(method = "LOOCV", savePredictions = "final")
  ctrl_kein <- trainControl(method = "none")

  set.seed(42); lm_cv  <- train(reformulate(praed_lm, "y"), data = df, method = "lm", trControl = ctrl_cv)
  set.seed(42); rf_cv  <- train(reformulate(praed_rf, "y"), data = df, method = "rf",
                                trControl = ctrl_cv, tuneGrid = rf_grid)
  set.seed(42); lm_ins <- train(reformulate(praed_lm, "y"), data = df, method = "lm", trControl = ctrl_kein)
  set.seed(42); rf_ins <- train(reformulate(praed_rf, "y"), data = df, method = "rf",
                                trControl = ctrl_kein, tuneGrid = rf_grid)

  if (stufe == "voll") {
    speichere <- function(mod, praed, typ) {
      saveRDS(list(modell = mod, praediktoren = praed, zielvariable = ziel,
                   gruppe = gruppe, stufe = stufe, modelltyp = typ, trainingsdaten = df),
              sprintf("Ergebnisse/Modelle/modell_%s_%s_voll.rds", gruppe, typ))
    }
    speichere(lm_cv, praed_lm, "LM")
    speichere(rf_cv, praed_rf, "RF")
  }

  pred_cv  <- function(mod) expm1(mod$pred[order(mod$pred$rowIndex), "pred"])
  pred_ins <- function(mod) expm1(predict(mod, df))

  kennzahlen <- function(vorher) {
    c(R2   = cor(beob, vorher)^2,
      MAE  = mean(abs(beob - vorher)),
      RMSE = sqrt(mean((beob - vorher)^2)))
  }

  eintrag <- function(modell, n_praed, cv, ins) {
    k_cv <- kennzahlen(cv)
    data.frame(
      Gruppe = gruppe, Stufe = stufe, Modell = modell,
      N_Praediktoren = n_praed, N_Plots = nrow(df),
      R2_InSample = round(kennzahlen(ins)[["R2"]], 3),
      R2_LOOCV    = round(k_cv[["R2"]], 3),
      Differenz   = round(kennzahlen(ins)[["R2"]] - k_cv[["R2"]], 3),
      MAE_LOOCV   = round(k_cv[["MAE"]], 2),
      RMSE_LOOCV  = round(k_cv[["RMSE"]], 2)
    )
  }

  bind_rows(
    eintrag("LM", length(praed_lm), pred_cv(lm_cv), pred_ins(lm_ins)),
    eintrag("RF", length(praed_rf), pred_cv(rf_cv), pred_ins(rf_ins))
  )
}


# --- Alle Gruppen und Stufen ---

ergebnisse <- list()

for (k in konfig) {
  for (stufe in names(k$daten)) {
    df <- k$daten[[stufe]]
    if (!is.na(k$bundesland)) df <- df |> filter(Bundesland == k$bundesland)

    message(k$gruppe, " | ", stufe, " | n = ", nrow(df))
    ergebnisse[[paste(k$gruppe, stufe)]] <- modelliere(df, k$ziel, k$gruppe, stufe)
  }
}

alle_stufen <- bind_rows(ergebnisse)
write.csv(alle_stufen, "Ergebnisse/Modellergebnisse.csv", row.names = FALSE)

message("\nStufe 'voll':")
print(alle_stufen |> filter(Stufe == "voll") |>
        select(Gruppe, Modell, N_Plots, R2_InSample, R2_LOOCV, Differenz),
      row.names = FALSE)
