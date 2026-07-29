# Schritt 4: Explorative Datenanalyse
#
# Rein beschreibend. Es wird nichts automatisch ausgeschlossen - welche
# Metriken ins Modell kommen, ist eine fachliche Entscheidung (Skript 5).
# Ausgewertet wird nur die Stufe "voll".
#
# Output: Ergebnisse/EDA_Zielgroessen.csv               Verteilung der Zielgroessen
#         Ergebnisse/EDA_Korrelation_Metriken_Ziel.csv  Metrik <-> Zielgroesse
#         Ergebnisse/EDA_Multikollinearitaet_NRD.csv    die beiden LM-Praediktoren

library(dplyr)
library(moments)

# Praediktorenset des linearen Modells .
lm_fest <- c("nrd_50_130", "nrd_130_500")

train_solling_50_130 <- readRDS("Ergebnisse/train_solling_50_130_stufen.rds")[["voll"]]
train_solling_ab50   <- readRDS("Ergebnisse/train_solling_ab50_stufen.rds")[["voll"]]
train_NRWTH          <- readRDS("Ergebnisse/train_NRWTH_stufen.rds")[["voll"]]

gruppen <- list(
  "Solling 0.5-1.3m" = list(df = train_solling_50_130, ziel = "n_hk05_13_ha"),
  "Solling ab 0.5m"  = list(df = train_solling_ab50,   ziel = "n_ab_50_ha"),
  "NRW"              = list(df = train_NRWTH |> filter(Bundesland == "NRW"), ziel = "DG_Strauchschicht"),
  "TH"               = list(df = train_NRWTH |> filter(Bundesland == "TH"),  ziel = "DG_Strauchschicht"),
  "NRW+TH gepoolt"   = list(df = train_NRWTH, ziel = "DG_Strauchschicht")
)


metrik_namen <- function(df, zielvar) {
  df |> select(where(is.numeric)) |> select(-all_of(zielvar)) |> names()
}


# --- 1) Verteilung der Zielgroessen ---


zielgroessen <- bind_rows(lapply(names(gruppen), function(g) {
  y <- gruppen[[g]]$df[[gruppen[[g]]$ziel]]
  data.frame(
    Gruppe   = g,
    Ziel     = gruppen[[g]]$ziel,
    n        = length(y),
    n_null   = sum(y == 0),
    mean     = round(mean(y), 2),
    median   = round(median(y), 2),
    min      = round(min(y), 2),
    max      = round(max(y), 2),
    schiefe  = round(moments::skewness(y), 2)
  )
}))

write.csv(zielgroessen, "Ergebnisse/EDA_Zielgroessen.csv", row.names = FALSE)


# --- 2) Korrelation jeder Metrik mit der Zielgroesse ---

# Drei Varianten, weil sie unterschiedliche Fragen beantworten:
# roh   = linearer Zusammenhang auf der Originalskala
# log1p = auf der Skala, auf der Skript 5 tatsaechlich modelliert
# Spearman = Rangkorrelation, robust gegen die starke Rechtsschiefe
korrelation_ziel <- function(df, zielvar, gruppe) {
  metriken <- metrik_namen(df, zielvar)
  y <- df[[zielvar]]

  data.frame(
    Gruppe          = gruppe,
    Metrik          = metriken,
    r_roh           = sapply(metriken, function(m) cor(df[[m]], y)),
    r_log1p         = sapply(metriken, function(m) cor(df[[m]], log1p(y))),
    r_Spearman      = sapply(metriken, function(m) cor(df[[m]], y, method = "spearman")),
    row.names = NULL
  ) |>
    arrange(desc(abs(r_roh))) |>
    mutate(across(where(is.numeric), ~round(., 3)))
}

korr_ziel <- bind_rows(lapply(names(gruppen), function(g)
  korrelation_ziel(gruppen[[g]]$df, gruppen[[g]]$ziel, g)))

write.csv(korr_ziel, "Ergebnisse/EDA_Korrelation_Metriken_Ziel.csv", row.names = FALSE)


# --- 3) Multikollinearitaet der beiden LM-Praediktoren ---

multikoll <- bind_rows(lapply(names(gruppen), function(g) {
  df <- gruppen[[g]]$df
  r <- cor(df[[lm_fest[1]]], df[[lm_fest[2]]])
  data.frame(Gruppe = g, r = round(r, 3), VIF = round(1 / (1 - r^2), 2))
}))

write.csv(multikoll, "Ergebnisse/EDA_Multikollinearitaet_NRD.csv", row.names = FALSE)

print(zielgroessen, row.names = FALSE)
print(multikoll, row.names = FALSE)
