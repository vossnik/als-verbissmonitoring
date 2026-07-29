# Schritt 1: Punktwolken vorbereiten und ausduennen
#
# NRW/TH-Plots werden aus den Koordinaten als 10x10 m Quadrate angelegt und
# hoehennormalisiert. Danach werden beide Datensaetze auf mehrere Zieldichten
# ausgeduennt, jeweils mit homogenize() und random() im Vergleich.
#
# Die Solling-Plots liegen bereits als fertig geclippte Kreisplots vor und
# muessen nur noch ausgeduennt werden.

library(lidR)
library(sf)
library(dplyr)
library(future)
library(future.apply)


plan(multisession)

pfad_nrwth_roh   <- "Daten/NRW_TH/Laserdaten/"
pfad_nrwth_norm  <- "Daten/NRW_TH/Laserdaten_norm_plot/"
pfad_solling_voll <- "Daten/Solling/Laserdaten_3m/"


stufen_nrwth   <- c(20, 15, 10, 5, 2)
stufen_solling <- c(40, 30, 25, 20, 15, 10, 5, 2)

methoden <- c("homog", "random")

# Gitterweite von homogenize()
res_homogenize_nrwth   <- 2   # m
res_homogenize_solling <- 1   # m

# Pulsbasierte Ausdünnung Ja/Nein
use_pulse_nrwth   <- TRUE
use_pulse_solling <- FALSE


r_halbkante_nrwth <- 5              # Halbe Kantenlaenge des 10x10 m Quadratplots
puffer_norm       <- 5              # Zusatzpuffer fuer die Höhennormalisierung
flaeche_nrwth     <- (2 * r_halbkante_nrwth)^2   
flaeche_solling   <- pi * 3^2

ordner_stufe <- function(datensatz, methode, dichte) {
  basis <- if (datensatz == "NRW_TH") "Daten/NRW_TH" else "Daten/Solling"
  sprintf("%s/Laserdaten_%s_%dpkt/", basis, methode, dichte)
}

ctg_nrwth_roh <- catalog(pfad_nrwth_roh)
ctg_solling   <- catalog(pfad_solling_voll)
projection(ctg_solling) <- sp::CRS(SRS_string = "EPSG:25832")

coords_nrwth <- read.csv("Daten/NRW_TH/coordinates.csv") |> rename(Plot = plot)
feld_nrwth   <- read.csv2("Daten/NRW_TH/data.csv")

# Plots ohne Felddaten ausschließen.
coords_nrwth <- coords_nrwth |> semi_join(feld_nrwth, by = "Plot")


plots_nrwth <- coords_nrwth |>
  st_as_sf(coords = c("long", "lat"), crs = 4326) |>
  st_transform(25832) |>
  st_buffer(dist = r_halbkante_nrwth, endCapStyle = "SQUARE", joinStyle = "MITRE", mitreLimit = 1)

dir.create(pfad_nrwth_norm, showWarnings = FALSE, recursive = TRUE)




# --- NRW/TH normalisieren ---


future_lapply(seq_len(nrow(plots_nrwth)), function(i) {
  library(lidR); library(sf)

  poly <- plots_nrwth[i, ]
  pid  <- as.character(poly$Plot)

  aoi <- st_buffer(poly, dist = puffer_norm)
  las <- clip_roi(ctg_nrwth_roh, aoi)
  if (is.null(las) || is.empty(las)) return(invisible(NULL))

  las <- normalize_height(las, knnidw())
  las <- clip_roi(las, poly)
  if (is.null(las) || is.empty(las)) return(invisible(NULL))

  writeLAS(las, paste0(pfad_nrwth_norm, pid, ".laz"))
}, future.seed = TRUE)


# --- Ausduennung ---

duenne_aus <- function(las, methode, dichte, res, use_pulse) {
  tryCatch({
    if (use_pulse) las <- retrieve_pulses(las)
    if (methode == "homog") decimate_points(las, homogenize(dichte, res = res, use_pulse = use_pulse))
    else                    decimate_points(las, random(dichte, use_pulse = use_pulse))
  }, error = function(e) NULL)
}

kontrolle_log <- list()

duenne_solling <- function(methode, dichte) {
  ordner   <- ordner_stufe("Solling", methode, dichte)
  res_lok  <- res_homogenize_solling
  puls_lok <- use_pulse_solling
  flaeche  <- flaeche_solling
  dir.create(ordner, showWarnings = FALSE)

  log <- future_lapply(ctg_solling$filename, function(datei) {
    library(lidR); library(tools)
    las <- readLAS(datei)
    if (is.null(las) || is.empty(las)) return(NULL)

    pid <- file_path_sans_ext(basename(datei))
    las_thin <- duenne_aus(las, methode, dichte, res_lok, puls_lok)
    if (is.null(las_thin) || is.empty(las_thin)) {
      return(data.frame(datensatz = "Solling", methode = methode, dichte = dichte,
                        plot = pid, punkte = 0, reale_dichte = 0))
    }

    projection(las_thin) <- sp::CRS(SRS_string = "EPSG:25832")
    writeLAS(las_thin, paste0(ordner, pid, ".laz"))
    n <- nrow(las_thin@data)
    data.frame(datensatz = "Solling", methode = methode, dichte = dichte,
               plot = pid, punkte = n, reale_dichte = n / flaeche)
  }, future.seed = TRUE)

  bind_rows(log)
}


duenne_nrwth <- function(methode, dichte) {
  ordner   <- ordner_stufe("NRW_TH", methode, dichte)
  res_lok  <- res_homogenize_nrwth
  puls_lok <- use_pulse_nrwth
  flaeche  <- flaeche_nrwth
  dir.create(ordner, showWarnings = FALSE)

  log <- future_lapply(seq_len(nrow(plots_nrwth)), function(i) {
    library(lidR); library(sf)
    poly <- plots_nrwth[i, ]
    pid  <- as.character(poly$Plot)
    las <- readLAS(paste0(pfad_nrwth_norm, pid, ".laz"))
    if (is.null(las) || is.empty(las)) return(NULL)

    las_thin <- duenne_aus(las, methode, dichte, res_lok, puls_lok)
    if (is.null(las_thin) || is.empty(las_thin)) {
      return(data.frame(datensatz = "NRW_TH", methode = methode, dichte = dichte,
                        plot = pid, punkte = 0, reale_dichte = 0))
    }

    writeLAS(las_thin, paste0(ordner, pid, ".laz"))
    n <- nrow(las_thin@data)
    data.frame(datensatz = "NRW_TH", methode = methode, dichte = dichte,
               plot = pid, punkte = n, reale_dichte = n / flaeche)
  }, future.seed = TRUE)

  bind_rows(log)
}

for (methode in methoden) {
  for (dichte in stufen_solling) {
    kontrolle_log[[paste("solling", methode, dichte)]] <- duenne_solling(methode, dichte)
    message("Solling ", methode, " fertig: ", dichte, " Pkt/m^2")
  }
  for (dichte in stufen_nrwth) {
    kontrolle_log[[paste("nrwth", methode, dichte)]] <- duenne_nrwth(methode, dichte)
    message("NRW/TH ", methode, " fertig: ", dichte, " Pkt/m^2")
  }
}


# --- Kontrolle: wurde die Zieldichte erreicht? ---

punktdichte_kontrolle <- bind_rows(kontrolle_log) |>
  group_by(datensatz, methode, dichte) |>
  summarise(
    n_plots               = n(),
    n_leer                = sum(punkte == 0),
    mittlere_reale_dichte = mean(reale_dichte[reale_dichte > 0]),
    erreichung_prozent    = round(mean(reale_dichte[reale_dichte > 0]) / dichte[1] * 100, 1),
    .groups = "drop"
  ) |>
  arrange(datensatz, methode, desc(dichte))

dir.create("Ergebnisse", showWarnings = FALSE)
write.csv(punktdichte_kontrolle, "Ergebnisse/Punktdichte_Kontrolle.csv", row.names = FALSE)
