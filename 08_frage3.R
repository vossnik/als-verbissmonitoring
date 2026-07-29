# Schritt 8: Auswertung Forschungsfrage 3
#
# Steigt der Vorhersagefehler mit zunehmender Ueberschirmung?
#
#
# Output: Ergebnisse/Tab_FF3_Wertebereiche.csv     Mittelwert und Spannweite
#         Ergebnisse/Tab_FF3_Korrelationen.csv     Pearson / Spearman
#         Ergebnisse/FF3_Korrelationen_komplett.csv  mit p-Werten, als Beleg
#         Ergebnisse/Grafiken/G_FF3_Fehler_ueber_Schirm.png

library(dplyr)
library(tidyr)
library(ggplot2)

dir.create("Ergebnisse/Grafiken", recursive = TRUE, showWarnings = FALSE)

gruppen <- c(
  "NRW_TH_gepoolt" = "NRW + TH gepoolt",
  "NRW"            = "NRW",
  "Thueringen"     = "Thüringen",
  "Solling_50_130" = "Solling 0,5–1,3 m",
  "Solling_ab50"   = "Solling ab 0,5 m"
)


masse <- c("anteil_schirm", "kronenschluss_5m", "anteil_bodennah")

# Dezimalkomma fuer die Textspalten, damit die Tabellen direkt in Word passen.
komma <- function(x, n = 3) sub("\\.", ",", formatC(x, format = "f", digits = n))


# --- Fehler je Plot aus den gespeicherten Modellen ---

fehler_einer_gruppe <- function(g) {
  obj <- readRDS(sprintf("Ergebnisse/Modelle/modell_%s_LM_voll.rds", g))
  df  <- obj$trainingsdaten

  fehlt <- setdiff(masse, names(df))
  if (length(fehlt) > 0) {
    stop("Schirmmasse fehlen in den Trainingsdaten (", paste(fehlt, collapse = ", "),
         "). Skript 2, 3 und 5 neu laufen lassen.")
  }


  pred <- obj$modell$pred[order(obj$modell$pred$rowIndex), ]

  data.frame(
    Gruppe     = gruppen[g],
    Plot       = as.character(df$Plot),
    beobachtet = df[[obj$zielvariable]],
    abs_fehler = abs(df[[obj$zielvariable]] - expm1(pred$pred))
  ) |>
    bind_cols(df |> select(all_of(masse)))
}

fehler <- bind_rows(lapply(names(gruppen), fehler_einer_gruppe)) |>
  mutate(Gruppe = factor(Gruppe, levels = gruppen))

lang <- fehler |>
  pivot_longer(all_of(masse), names_to = "Schirmmass", values_to = "Wert") |>
  mutate(Schirmmass = factor(Schirmmass, levels = masse))


# --- Kennzahlen je Gruppe und Mass ---

kennzahlen <- lang |>
  group_by(Gruppe, Schirmmass) |>
  summarise(
    n          = n(),
    Mittelwert = mean(Wert),
    Min        = min(Wert),
    Max        = max(Wert),
    r_Pearson  = cor(Wert, abs_fehler),
    p_Pearson  = cor.test(Wert, abs_fehler)$p.value,
    r_Spearman = cor(Wert, abs_fehler, method = "spearman"),
    .groups = "drop"
  )

write.csv2(kennzahlen |> mutate(across(where(is.numeric), ~round(., 3))),
           "Ergebnisse/FF3_Korrelationen_komplett.csv", row.names = FALSE)


# --- Tabelle 1: Wertebereiche der drei Masse ---

tab_bereiche <- kennzahlen |>
  transmute(Gruppe, Schirmmass,
            Wert = paste0(komma(Mittelwert), " (", komma(Min, 2), "–", komma(Max, 2), ")")) |>
  pivot_wider(names_from = Schirmmass, values_from = Wert)

write.csv2(tab_bereiche, "Ergebnisse/Tab_FF3_Wertebereiche.csv", row.names = FALSE)


# --- Tabelle 2: Korrelationen, Pearson / Spearman ---

tab_korr <- kennzahlen |>
  transmute(Gruppe, n, Schirmmass,
            Wert = paste0(komma(r_Pearson), " / ", komma(r_Spearman))) |>
  pivot_wider(names_from = Schirmmass, values_from = Wert)

write.csv2(tab_korr, "Ergebnisse/Tab_FF3_Korrelationen.csv", row.names = FALSE)


# --- Grafik ---

beschriftung <- kennzahlen |>
  mutate(label = sprintf("r = %.2f (p = %.3f)", r_Pearson, p_Pearson))

p <- ggplot(lang, aes(Wert, abs_fehler)) +
  geom_point(size = 1.6, alpha = 0.6, colour = "grey25") +
  geom_smooth(method = "lm", se = TRUE, colour = "red", linewidth = 0.7) +
  geom_text(data = beschriftung, aes(x = Inf, y = Inf, label = label),
            hjust = 1.05, vjust = 1.6, size = 2.9, inherit.aes = FALSE) +
  facet_grid(Schirmmass ~ Gruppe, scales = "free") +
  labs(title = "Modellfehler über der Überschirmung",
       subtitle = "Lineares Modell ohne Schirmmaß als Prädiktor, Stufe „voll“. Steigende Gerade = Hinweis auf Kronenschirmeffekt.",
       x = "Wert des Schirmmaßes", y = "Absoluter Vorhersagefehler",
       caption = "Achsen je Feld frei skaliert. NRW und Thüringen in Prozentpunkten, Solling in Stück je Hektar.") +
  theme_minimal(base_size = 10) +
  theme(plot.title = element_text(face = "bold"))

ggsave("Ergebnisse/Grafiken/G_FF3_Fehler_ueber_Schirm.png", p, width = 13, height = 8, dpi = 300)

cat("\nKleinster p-Wert:", round(min(kennzahlen$p_Pearson), 3),
    "| signifikant auf 5 %:", sum(kennzahlen$p_Pearson < 0.05), "von", nrow(kennzahlen), "\n")
print(as.data.frame(tab_korr), row.names = FALSE)
