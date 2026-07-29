# Schritt 3: Trainingsdaten erstellen
#
# Verknuepft die ALS-Metriken aus Schritt 2 mit den Felddaten. Ergebnis sind
# drei Listen mit je einer Trainingstabelle pro Punktdichtestufe.
#
# Zielvariablen:
#   NRW/TH:            DG_Strauchschicht (Deckungsgrad Strauchschicht, %)
#   Solling 0.5-1.3 m: n_hk05_13_ha (Stammzahl/ha, verbissrelevante Hoehe)
#   Solling ab 0.5 m:  n_ab_50_ha   (Stammzahl/ha, gesamte Verjuengung)
#
# Output: Ergebnisse/train_*_stufen.rds

library(dplyr)

metrik_spalten <- c(
  "dichte_0_50", "dichte_50_130", "dichte_130_500", "punktdichte",
  "cv_z", "sd_z", "h50", "h90", "h95", "anteil_multiple_return",
  "anteil_schirm", "kronenschluss_5m", "anteil_bodennah",
  "nrd_50_130", "nrd_130_500"
)

metriken_solling <- readRDS("Ergebnisse/metriken_SOLLING.rds")
metriken_nrwth   <- readRDS("Ergebnisse/metriken_NRWTH.rds")


# --- Plot-IDs angleichen ---

bereinige_solling_id <- function(df) {
  if (nrow(df) == 0) return(df)
  df |> mutate(Plot = sub("^([0-9]+)[A-Za-z]+$", "\\1", Plot))
}
metriken_solling <- lapply(metriken_solling, bereinige_solling_id)


metriken_solling <- lapply(metriken_solling, function(df) distinct(df, Plot, 
                                                                   .keep_all = TRUE))
metriken_nrwth   <- lapply(metriken_nrwth,   function(df) distinct(df, Plot, 
                                                                   .keep_all = TRUE))


# --- Felddaten ---

feld_nrwth <- read.csv2("Daten/NRW_TH/data.csv") |>
  select(Plot, Bundesland, DG_Strauchschicht) |>
  distinct(Plot, .keep_all = TRUE)

inventur_solling <- read.csv("Daten/Solling/bi_solling_verjuenungsinventur.csv")

inventur_plot <- inventur_solling |>
  group_by(DatPh2_KSPNr) |>
  summarise(
    n_hk05_13 = sum(DatPh2_Verj_HK05_13, na.rm = TRUE),
    n_hk13    = sum(DatPh2_Verj_HK13,    na.rm = TRUE),
    .groups = "drop"
  ) |>
  mutate(n_ab_50 = n_hk05_13 + n_hk13, Plot = as.character(DatPh2_KSPNr))


ids_fehlend <- setdiff(inventur_plot$Plot, metriken_solling[["voll"]]$Plot)
message("Solling-Inventurplots: ", nrow(inventur_plot),
        " | davon ohne ALS-Match: ", length(ids_fehlend))

# Stammzahlen ueber die Plotflaeche auf Hektar hochrechnen.
inventur_plot <- inventur_plot |>
  inner_join(metriken_solling[["voll"]] |> select(Plot, flaeche), by = "Plot") |>
  mutate(
    n_hk05_13_ha = n_hk05_13 / flaeche * 10000,
    n_ab_50_ha   = n_ab_50   / flaeche * 10000
  )


# --- Trainingstabellen je Stufe ---

baue_trainingsdaten <- function(metrik_liste, feld_df, behalten) {
  lapply(names(metrik_liste), function(stufe) {
    metrik_liste[[stufe]] |>
      inner_join(feld_df, by = "Plot") |>
      select(any_of(behalten)) |>
      na.omit() |>
      mutate(Stufe = stufe, .before = 1)
  }) |> setNames(names(metrik_liste))
}

train_solling_50_130_stufen <- baue_trainingsdaten(
  metriken_solling, inventur_plot, c("Plot", "n_hk05_13_ha", metrik_spalten)
)
train_solling_ab50_stufen <- baue_trainingsdaten(
  metriken_solling, inventur_plot, c("Plot", "n_ab_50_ha", metrik_spalten)
)
train_NRWTH_stufen <- baue_trainingsdaten(
  metriken_nrwth, feld_nrwth, c("Plot", "Bundesland", "DG_Strauchschicht", metrik_spalten)
)

saveRDS(train_solling_50_130_stufen, "Ergebnisse/train_solling_50_130_stufen.rds")
saveRDS(train_solling_ab50_stufen,   "Ergebnisse/train_solling_ab50_stufen.rds")
saveRDS(train_NRWTH_stufen,          "Ergebnisse/train_NRWTH_stufen.rds")


