# Schritt 2: ALS-Metriken je Plot und Stufe
#
# Liest die Punktwolken aus Schritt 1  und berechnet je Plot 15 Strukturmetriken.
#
# Output: Ergebnisse/metriken_NRWTH.rds, Ergebnisse/metriken_SOLLING.rds
#         Beides Listen mit einem data.frame je Stufe.

library(lidR)
library(dplyr)
library(future)
library(future.apply)

pfad_nrwth_norm   <- "Daten/NRW_TH/Laserdaten_norm_plot/"
pfad_solling_voll <- "Daten/Solling/Laserdaten_3m/"


stufen_nrwth   <- c(20, 15, 10, 5, 2)
stufen_solling <- c(40, 30, 25, 20, 15, 10, 5, 2)
methoden       <- c("homog", "random")

flaeche_nrwth   <- 10 * 10
flaeche_solling <- pi * 3^2

ordner_stufe <- function(datensatz, methode, dichte) {
  basis <- if (datensatz == "NRW_TH") "Daten/NRW_TH" else "Daten/Solling"
  sprintf("%s/Laserdaten_%s_%dpkt/", basis, methode, dichte)
}

plan(multisession)


# --- Metriken einer einzelnen Punktwolke ---

berechne_metriken <- function(las, flaeche) {
  pts <- las@data
  n <- nrow(pts)

  n_0_50    <- sum(pts$Z <= 0.5)
  n_50_130  <- sum(pts$Z > 0.5 & pts$Z <= 1.3)
  n_130_500 <- sum(pts$Z > 1.3 & pts$Z <= 5.0)
  n_bis_130 <- sum(pts$Z <= 1.3)
  n_bis_500 <- sum(pts$Z <= 5.0)

  first_returns <- pts[pts$ReturnNumber == 1, ]
  h_perzentile <- quantile(first_returns$Z, probs = c(0.50, 0.90, 0.95), na.rm = TRUE)
  h50 <- h_perzentile[["50%"]]
  h90 <- h_perzentile[["90%"]]
  h95 <- h_perzentile[["95%"]]

  data.frame(
    dichte_0_50            = n_0_50 / flaeche,
    dichte_50_130          = n_50_130 / flaeche,
    dichte_130_500         = n_130_500 / flaeche,
    punktdichte            = n / flaeche,
    cv_z                   = sd(pts$Z) / mean(pts$Z),
    sd_z                   = sd(pts$Z),
    h50                    = h50,
    h90                    = h90,
    h95                    = h95,
    anteil_multiple_return = sum(pts$NumberOfReturns > 1) / n,
    anteil_schirm          = sum(first_returns$Z > 0.8 * h90) / nrow(first_returns),
    kronenschluss_5m       = sum(first_returns$Z > 5) / nrow(first_returns),
    anteil_bodennah        = n_0_50 / n,
    nrd_50_130             = ifelse(n_bis_130 > 0, n_50_130 / n_bis_130, NA_real_),
    nrd_130_500            = ifelse(n_bis_500 > 0, n_130_500 / n_bis_500, NA_real_),

    flaeche                = flaeche   # Skript 3 rechnet damit auf Hektar hoch
  )
}


# --- Ordner je Stufe ---

ordner_je_stufe <- function(datensatz) {
  dichten <- if (datensatz == "NRW_TH") stufen_nrwth else stufen_solling
  voll    <- if (datensatz == "NRW_TH") pfad_nrwth_norm else pfad_solling_voll

  kombis <- expand.grid(methode = methoden, dichte = dichten, stringsAsFactors = FALSE)
  c(voll = voll,
    setNames(ordner_stufe(datensatz, kombis$methode, kombis$dichte),
             paste0(kombis$methode, "_", kombis$dichte, "pkt")))
}


# --- Berechnung ---

metriken_einer_stufe <- function(ordner, flaeche, filtern_hoehen) {
  dateien <- list.files(ordner, pattern = "\\.la[sz]$", full.names = TRUE)

  ergebnisse <- future_lapply(dateien, function(datei) {
    library(lidR)
    las <- readLAS(datei)
    if (is.null(las) || is.empty(las)) return(NULL)
    
    if (filtern_hoehen) las <- filter_poi(las, Z >= -0.5, Z <= 50)
    if (is.null(las) || is.empty(las)) return(NULL)

    m <- berechne_metriken(las, flaeche)
    m$Plot <- tools::file_path_sans_ext(basename(datei))
    m
  }, future.seed = TRUE)

  bind_rows(ergebnisse)
}

metriken_je_datensatz <- function(pfade, flaeche, filtern_hoehen) {
  lapply(names(pfade), function(s) metriken_einer_stufe(pfade[[s]], flaeche, 
                                                        filtern_hoehen)) |>
    setNames(names(pfade))
}

metriken_nrwth   <- metriken_je_datensatz(ordner_je_stufe("NRW_TH"),  
                                          flaeche_nrwth,   filtern_hoehen = TRUE)
metriken_solling <- metriken_je_datensatz(ordner_je_stufe("Solling"), 
                                          flaeche_solling, filtern_hoehen = FALSE)

dir.create("Ergebnisse", showWarnings = FALSE)
saveRDS(metriken_nrwth,   "Ergebnisse/metriken_NRWTH.rds")
saveRDS(metriken_solling, "Ergebnisse/metriken_SOLLING.rds")

