# =============================================================================
# Codifica del file: UTF-8
# fig_2_14_esito_piano.R
# Figura 2.14 – Esito rispetto al piano, per classe: costo e durata.
# Dati: Nablito ABE v1.0-tesi, data/processed/audit_previsto_effettivo.csv
# (src/data/audit_previsto_effettivo.py, dataset di lavoro intero, 1.359.176
# progetti; la durata sui 1.150.298 progetti con durata pianificata > 0).
# =============================================================================

source("00_tema_tesi.R")

audit <- read.csv("audit_previsto_effettivo.csv", encoding = "UTF-8")
audit <- audit[audit$macro_classe != "TOTALE", ]
nomi <- c(lavori_pubblici = "Lavori pubblici",
          investimenti_privati_cofinanziati = "Investimenti privati\ncofinanziati",
          servizi = "Servizi")
lungo <- rbind(
  data.frame(classe = nomi[audit$macro_classe], grandezza = "Costo",
             esito = rep(c("Sopra il piano", "Uguale al piano", "Sotto il piano"), each = nrow(audit)),
             pct = c(audit$pct_costo_eff_maggiore_previsto, audit$pct_costo_eff_uguale_previsto,
                     audit$pct_costo_eff_minore_previsto)),
  data.frame(classe = nomi[audit$macro_classe], grandezza = "Durata",
             esito = rep(c("Sopra il piano", "Uguale al piano", "Sotto il piano"), each = nrow(audit)),
             pct = c(audit$pct_durata_eff_maggiore_pianificata, audit$pct_durata_eff_uguale_pianificata,
                     audit$pct_durata_eff_minore_pianificata))
)
lungo$classe <- factor(lungo$classe, levels = rev(nomi))
lungo$esito <- factor(lungo$esito, levels = c("Sopra il piano", "Uguale al piano", "Sotto il piano"))

g <- ggplot(lungo, aes(x = pct, y = classe, fill = esito)) +
  geom_col(width = 0.62, position = position_stack(reverse = TRUE)) +
  geom_text(aes(label = ifelse(pct >= 5, paste0(label_number(accuracy = 0.1, decimal.mark = ",")(pct), "%"), "")),
            position = position_stack(vjust = 0.5, reverse = TRUE),
            family = font_tesi, size = 2.9,
            colour = ifelse(lungo$esito == "Uguale al piano", "#333333", "white")) +
  facet_wrap(~ grandezza) +
  scale_fill_manual(values = c("Sopra il piano" = pal_tesi[["corallo"]],
                               "Uguale al piano" = pal_tesi[["grigio"]],
                               "Sotto il piano" = pal_tesi[["blu"]])) +
  scale_x_continuous(labels = function(x) paste0(x, "%"), breaks = c(0, 50, 100),
                     expand = expansion(mult = c(0, 0.01))) +
  labs(x = "Quota di progetti", y = NULL) +
  tema_tesi(base_size = 10) +
  theme(panel.grid.major.y = element_blank(), legend.position = "top",
        strip.text = element_text(family = font_tesi, size = 10.5, face = "bold"),
        panel.spacing.x = unit(0.8, "cm"))

salva_figura(g, "fig_2_14_esito_piano.png", altezza_cm = 6.8)
