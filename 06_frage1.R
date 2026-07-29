# Schritt 6: Auswertung Forschungsfrage 1
#
# Wie genau laesst sich die Verjuengung aus ALS-Metriken ableiten?
# Ausgewertet wird die Stufe "voll", also die native Punktdichte.
#
#
#
# Output: Ergebnisse/Tab_FF1_Modellguete.csv
#         Ergebnisse/Tab_FF1_Fehlermasse.csv
#         Ergebnisse/Grafiken/G_FF1_beobachtet_vs_vorhergesagt.png

library(dplyr)
library(ggplot2)

dir.create("Ergebnisse/Grafiken", recursive = TRUE, showWarnings = FALSE)


gruppen <- c(
  "NRW_TH_gepoolt" = "NRW + TH gepoolt",
  "NRW"            = "NRW",
  "Thueringen"     = "Thüringen",
  "Solling_50_130" = "Solling 0,5–1,3 m",
  "Solling_ab50"   = "Solling ab 0,5 m"
)

lade_modell <- function(gruppe, typ) {
  readRDS(sprintf("Ergebnisse/Modelle/modell_%s_%s_voll.rds", gruppe, typ))
}

ergebnisse <- read.csv("Ergebnisse/Modellergebnisse.csv") |>
  filter(Stufe == "voll")


# --- Tabelle 1: Modellguete je Gruppe und Modelltyp ---

tab_guete <- ergebnisse |>
  mutate(Gruppe = factor(gruppen[Gruppe], levels = gruppen)) |>
  arrange(Gruppe, Modell != "LM") |>   # LM vor RF
  select(Gruppe, Modell,
         n = N_Plots,
         R2_InSample, R2_LOOCV, Differenz)

write.csv2(tab_guete, "Ergebnisse/Tab_FF1_Modellguete.csv", row.names = FALSE)


# --- Tabelle 2: Fehlermasse des LM gegen die Lage der Zielgroesse ---

# Ohne die Lagemasse ist ein MAE von 2761 Stueck/ha nicht einzuordnen.
# Mittelwert und Median kommen aus den Trainingsdaten im Modellobjekt, damit
# sie garantiert zu derselben Plotauswahl gehoeren wie die Fehlermasse.
lage <- bind_rows(lapply(names(gruppen), function(g) {
  obj <- lade_modell(g, "LM")
  y <- obj$trainingsdaten[[obj$zielvariable]]
  data.frame(Gruppe = gruppen[g],
             Mittelwert_Ziel = round(mean(y), 1),
             Median_Ziel     = round(median(y), 1))
}))

tab_fehler <- ergebnisse |>
  filter(Modell == "LM") |>
  mutate(Gruppe = gruppen[Gruppe]) |>
  select(Gruppe, MAE_LOOCV, RMSE_LOOCV) |>
  left_join(lage, by = "Gruppe") |>
  mutate(Gruppe = factor(Gruppe, levels = gruppen)) |>
  arrange(Gruppe)

write.csv2(tab_fehler, "Ergebnisse/Tab_FF1_Fehlermasse.csv", row.names = FALSE)


# --- Grafik: beobachtet gegen vorhergesagt ---

# Die Vorhersagen stammen aus der Kreuzvalidierung, jeder Plot wurde also von
# einem Modell ohne diesen Plot vorhergesagt. Die gestrichelte Linie ist die
# 1:1-Gerade - je naeher die Punkte daran liegen, desto besser das Modell.
vorhersagen <- bind_rows(lapply(names(gruppen), function(g) {
  bind_rows(lapply(c("LM", "RF"), function(typ) {
    obj  <- lade_modell(g, typ)
    df   <- obj$trainingsdaten
    pred <- obj$modell$pred[order(obj$modell$pred$rowIndex), ]
    data.frame(Gruppe       = gruppen[g],
               Modell       = typ,
               beobachtet   = df[[obj$zielvariable]],
               vorhergesagt = expm1(pred$pred))
  }))
})) |>
  mutate(Gruppe = factor(Gruppe, levels = gruppen))

p <- ggplot(vorhersagen, aes(beobachtet, vorhergesagt, colour = Modell)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", colour = "grey40") +
  geom_point(size = 1.8, alpha = 0.7) +
  facet_wrap(~ Gruppe, scales = "free", nrow = 1) +
  scale_colour_manual(values = c(LM = "#1f78b4", RF = "#e31a1c")) +
  labs(title = "Beobachtete gegenüber vorhergesagter Verjüngung",
       subtitle = "Stufe „voll“, Vorhersagen aus der Leave-One-Out-Kreuzvalidierung. Gestrichelt: 1:1-Linie.",
       x = "beobachtet", y = "vorhergesagt",
       caption = "NRW und Thüringen in Prozentpunkten Deckungsgrad, Solling in Stück je Hektar.") +
  theme_minimal(base_size = 11) +
  theme(legend.position = "bottom", plot.title = element_text(face = "bold"))

ggsave("Ergebnisse/Grafiken/G_FF1_beobachtet_vs_vorhergesagt.png",
       p, width = 13, height = 4.5, dpi = 300)

print(tab_guete, row.names = FALSE)
print(tab_fehler, row.names = FALSE)
