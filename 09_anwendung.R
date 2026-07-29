# Schritt 9: Eignung fuer die Vorstratifizierung
#
# Taugt das Modell, um die Flaeche in zwei Straten zu teilen - lohnt eine
# Aufnahme oder nicht?
#
#
# Es wird kein neues Modell gerechnet. Verwendet werden die Out-of-Fold-
# Vorhersagen aus Skript 5, also Werte aus Modellen ohne den jeweiligen Plot.
#
# Output: Ergebnisse/Tab_ANW_Straten.csv    Arbeitspunkte, je Gruppe vier Zeilen
#         Ergebnisse/Tab_ANW_Tradeoff.csv   vollstaendige Kurve
#         Ergebnisse/Grafiken/G_ANW_Erfassung.png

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


schwellen <- list(
  "NRW_TH_gepoolt" = NA,
  "NRW"            = NA,
  "Thueringen"     = NA,
  "Solling_50_130" = 0,
  "Solling_ab50"   = NA
)


ziel_erfassung <- 0.90

komma <- function(x, n = 1) {
  x <- round(x, n)
  x[x == 0] <- 0
  sub("\\.", ",", formatC(x, format = "f", digits = n))
}


# --- Vorhersagen und Kurve je Gruppe ---

kurve_einer_gruppe <- function(g) {
  obj  <- readRDS(sprintf("Ergebnisse/Modelle/modell_%s_LM_voll.rds", g))
  df   <- obj$trainingsdaten
  pred <- obj$modell$pred[order(obj$modell$pred$rowIndex), ]

  beobachtet   <- df[[obj$zielvariable]]
  vorhergesagt <- expm1(pred$pred)

  schwelle <- schwellen[[g]]
  if (is.na(schwelle)) schwelle <- median(beobachtet)

  # Nach Vorhersage absteigend sortieren: zuerst die Flaechen, die das Modell
  # fuer am verjuengungsreichsten haelt.
  reihenfolge <- order(vorhergesagt, decreasing = TRUE)
  relevant    <- beobachtet[reihenfolge] > schwelle

  data.frame(
    Gruppe        = gruppen[g],
    Schwelle      = schwelle,
    Rang          = seq_along(relevant),
    Flaechenteil  = seq_along(relevant) / length(relevant),
    Erfassung     = cumsum(relevant) / sum(relevant),
    Treffer       = cumsum(relevant) / seq_along(relevant),
    # Anteil relevanter Flaechen in der Gruppe insgesamt. Das ist die
    # Trefferquote einer zufaelligen Auswahl und damit der Massstab, an dem
    # sich die modellbasierte Auswahl messen lassen muss.
    Basisrate     = mean(relevant)
  )
}

kurve <- bind_rows(lapply(names(gruppen), kurve_einer_gruppe)) |>
  mutate(Gruppe = factor(Gruppe, levels = gruppen))

write.csv2(
  kurve |> mutate(across(c(Flaechenteil, Erfassung, Treffer, Basisrate), ~komma(. * 100, 1))),
  "Ergebnisse/Tab_ANW_Tradeoff.csv", row.names = FALSE
)


# --- Arbeitspunkte ---

# Berichtet wird an festen Flaechenanteilen statt an einem Erfassungsziel.
# Grund: Bei der erreichten Modellguete naehert sich die Kurve zum oberen Ende
# der Diagonale an, ein hohes Erfassungsziel ist also nur mit fast vollstaendiger
# Begehung zu erreichen. Die feste Flaechenvorgabe entspricht ausserdem der
# Praxis - das Begehungsbudget steht fest, nicht die Erfassungsrate.
#
# Treffer ist dabei die entscheidende Groesse: Sie sagt, welcher Anteil der
# angefahrenen Punkte tatsaechlich aufnahmefaehige Verjuengung traegt. Genau
# das ist das Ausgangsproblem - nicht, jede verjuengungsreiche Flaeche zu finden.
flaechen_ziele <- c(0.25, 0.50, 0.75)

bei_flaechenanteil <- function(ziel) {
  kurve |>
    filter(Flaechenteil <= ziel) |>
    group_by(Gruppe) |>
    slice_max(Flaechenteil, n = 1, with_ties = FALSE) |>
    ungroup() |>
    mutate(Vorgabe = ziel)
}

# Zusaetzlich der Punkt, an dem die Ziel-Erfassung erreicht wird. Er zeigt, wo
# die Grenze des Verfahrens liegt.
punkt_erfassung <- kurve |>
  filter(Erfassung >= ziel_erfassung) |>
  group_by(Gruppe) |>
  slice_min(Flaechenteil, n = 1, with_ties = FALSE) |>
  ungroup() |>
  mutate(Vorgabe = NA_real_)

arbeitspunkt <- bind_rows(lapply(flaechen_ziele, bei_flaechenanteil), punkt_erfassung)

tab_straten <- arbeitspunkt |>
  # Erst rechnen, dann formatieren: transmute() wertet der Reihe nach aus, eine
  # bereits in Text umgewandelte Spalte laesst sich nicht mehr subtrahieren.
  mutate(Gewinn = Treffer - Basisrate) |>
  transmute(
    Gruppe,
    Vorgabe = ifelse(is.na(Vorgabe), paste0(komma(ziel_erfassung * 100, 0), " % Erfassung"),
                     paste0(komma(Vorgabe * 100, 0), " % Fläche")),
    Schwelle            = komma(Schwelle),
    Flaeche_begangen    = komma(Flaechenteil * 100, 1),
    Erfassung           = komma(Erfassung * 100, 1),
    Treffer_im_Stratum  = komma(Treffer * 100, 1),
    Treffer_zufaellig   = komma(Basisrate * 100, 1),
    Gewinn_Prozentpunkte = komma(Gewinn * 100, 1)
  ) |>
  arrange(Gruppe)

write.csv2(tab_straten, "Ergebnisse/Tab_ANW_Straten.csv", row.names = FALSE)


# --- Grafik: Erfassung über begangenem Flächenanteil ---

p <- ggplot(kurve, aes(Flaechenteil, Erfassung)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", colour = "grey50") +
  geom_step(colour = "#1f78b4", linewidth = 0.8) +
  geom_point(data = filter(arbeitspunkt, !is.na(Vorgabe)),
             colour = "#e31a1c", size = 2.5) +
  facet_wrap(~ Gruppe, nrow = 1) +
  scale_x_continuous(labels = scales::percent_format(accuracy = 1)) +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
  labs(title = "Erfassung verjüngungsreicher Flächen über dem begangenen Flächenanteil",
       subtitle = "Flächen nach Vorhersage sortiert. Gestrichelt: Zufallserwartung. Rote Punkte: 25, 50 und 75 % der Fläche.",
       x = "begangener Flächenanteil", y = "Anteil erfasster verjüngungsreicher Flächen") +
  theme_minimal(base_size = 11) +
  theme(plot.title = element_text(face = "bold"))

ggsave("Ergebnisse/Grafiken/G_ANW_Erfassung.png", p, width = 13, height = 4.5, dpi = 300)

print(as.data.frame(tab_straten), row.names = FALSE)
