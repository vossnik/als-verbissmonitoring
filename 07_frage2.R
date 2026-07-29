# Schritt 7: Auswertung Forschungsfrage 2
#
# Welchen Einfluss haben die Punktdichte und das Ausduennungsverfahren auf die
# Modellguete?
#
# Output: Ergebnisse/Tab_FF2_Dichtestufen_gepoolt.csv   LM und RF, NRW/TH gepoolt
#         Ergebnisse/Tab_FF2_LM_alle_Gruppen.csv        Beleg fuer die Textabsaetze
#         Ergebnisse/Grafiken/G_FF2_Guete_ueber_Punktdichte.png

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

ergebnisse <- read.csv("Ergebnisse/Modellergebnisse.csv")


# --- Stufennamen zerlegen ---


stufen <- ergebnisse |>
  filter(Stufe != "voll") |>
  mutate(
    Verfahren  = ifelse(startsWith(Stufe, "homog_"), "homogenize", "random"),
    Zieldichte = as.numeric(gsub("[^0-9]", "", Stufe))
  )

referenz <- ergebnisse |> filter(Stufe == "voll")


# --- Tabelle 1: gepoolter Datensatz, LM und RF, beide Verfahren ---

grp <- "NRW_TH_gepoolt"

voll_beide <- bind_rows(
  referenz |> filter(Gruppe == grp) |> mutate(Verfahren = "homogenize"),
  referenz |> filter(Gruppe == grp) |> mutate(Verfahren = "random")
) |>
  mutate(Zieldichte = NA_real_)

tab_gepoolt <- bind_rows(voll_beide, stufen |> filter(Gruppe == grp)) |>
  select(Zieldichte, Modell, Verfahren, R2_LOOCV) |>
  pivot_wider(names_from = c(Modell, Verfahren), values_from = R2_LOOCV,
              names_sep = " ") |>

  select(Zieldichte, `LM homogenize`, `LM random`, `RF homogenize`, `RF random`) |>
  arrange(desc(Zieldichte)) |>          # NA (= voll) landet dabei zuletzt
  arrange(!is.na(Zieldichte)) |>        # ... deshalb voll wieder nach oben
  mutate(Zieldichte = ifelse(is.na(Zieldichte), "voll (nativ)",
                             paste0(Zieldichte, " Pkt/m²")))

write.csv2(tab_gepoolt, "Ergebnisse/Tab_FF2_Dichtestufen_gepoolt.csv", row.names = FALSE)


# --- Tabelle 2: lineares Modell, alle Gruppen ---


tab_lm <- stufen |>
  filter(Modell == "LM") |>
  mutate(Gruppe = factor(gruppen[Gruppe], levels = gruppen)) |>
  select(Gruppe, Zieldichte, Verfahren, R2_LOOCV) |>
  pivot_wider(names_from = Verfahren, values_from = R2_LOOCV) |>
  left_join(referenz |> filter(Modell == "LM") |>
              transmute(Gruppe = factor(gruppen[Gruppe], levels = gruppen),
                        voll = R2_LOOCV),
            by = "Gruppe") |>
  arrange(Gruppe, desc(Zieldichte))

write.csv2(tab_lm, "Ergebnisse/Tab_FF2_LM_alle_Gruppen.csv", row.names = FALSE)


# --- Grafik: Verlauf des linearen Modells je Gruppe ---

kurven <- stufen |>
  filter(Modell == "LM") |>
  mutate(Gruppe = factor(gruppen[Gruppe], levels = gruppen))

linien <- referenz |>
  filter(Modell == "LM") |>
  transmute(Gruppe = factor(gruppen[Gruppe], levels = gruppen), R2_voll = R2_LOOCV)

p <- ggplot(kurven, aes(Zieldichte, R2_LOOCV, colour = Verfahren)) +
  # inherit.aes = FALSE, weil linien die Spalte Verfahren nicht hat
  geom_hline(data = linien, aes(yintercept = R2_voll), inherit.aes = FALSE,
             linetype = "dashed", colour = "grey40", linewidth = 0.5) +
  geom_line(linewidth = 0.8) +
  geom_point(size = 2) +
  facet_wrap(~ Gruppe, nrow = 1) +
  scale_x_continuous(breaks = c(2, 5, 10, 15, 20, 25, 30, 40)) +
  scale_colour_manual(values = c(homogenize = "#1f78b4", random = "#e31a1c")) +
  labs(title = "Modellgüte des linearen Modells über der Punktdichte",
       x = "Zieldichte der Ausdünnung (Punkte/m²)",
       y = "Kreuzvalidiertes R² (LOOCV)",
       colour = "Ausdünnungsverfahren",
       caption = "Gestrichelt: Wert bei nativer Punktdichte. Für NRW/TH sind die Zieldichten Pulse je m².") +
  theme_minimal(base_size = 11) +
  theme(legend.position = "bottom",
        panel.grid.minor = element_blank(),
        plot.title = element_text(face = "bold"))

ggsave("Ergebnisse/Grafiken/G_FF2_Guete_ueber_Punktdichte.png",
       p, width = 13, height = 4.5, dpi = 300)

print(as.data.frame(tab_gepoolt), row.names = FALSE)
