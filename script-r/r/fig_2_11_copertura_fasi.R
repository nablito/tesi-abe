# =============================================================================
# Codifica del file: UTF-8
# fig_2_11_copertura_fasi.R
# Figura 2.11 – Copertura delle date pianificate ed effettive, per fase.
# Dati: Nablito ABE v1.0-tesi, file output_esplorazione.txt (metodologia
# disponibile su richiesta), sezione
# «Copertura date pianificate + effettive per fase» (dataset grezzo OpenCoesione,
# 1.855.230 progetti, dati al 30/04/2026). Valori riportati a mano dall'output.
# =============================================================================

source("00_tema_tesi.R")

copertura <- data.frame(
  fase = c("Progetto intero", "Stipula o attribuzione del finanziamento", "Esecuzione",
           "Progettazione esecutiva", "Collaudo", "Progettazione definitiva",
           "Progettazione preliminare", "Studio di fattibilità", "Aggiudicazione della gara"),
  pct  = c(80.0, 82.8, 74.7, 4.1, 3.7, 3.6, 3.5, 3.5, 0.6)
)
copertura$fase <- factor(copertura$fase, levels = copertura$fase[order(copertura$pct)])
copertura$scelta <- ifelse(copertura$fase == "Progetto intero", "Livello scelto", "Altre fasi")

g <- ggplot(copertura, aes(x = pct, y = fase, fill = scelta)) +
  geom_col(width = 0.68) +
  geom_text(aes(label = paste0(label_number(accuracy = 0.1, decimal.mark = ",")(pct), "%")),
            hjust = -0.15, family = font_tesi, size = 3.3, colour = "#333333") +
  scale_fill_manual(values = c("Livello scelto" = pal_tesi[["blu"]], "Altre fasi" = pal_tesi[["grigio"]])) +
  scale_x_continuous(limits = c(0, 100), breaks = seq(0, 100, 25),
                     labels = function(x) paste0(x, "%"), expand = expansion(mult = c(0, 0.02))) +
  labs(x = "Progetti con date pianificate ed effettive complete", y = NULL) +
  tema_tesi() +
  theme(legend.position = "top", panel.grid.major.y = element_blank())

salva_figura(g, "fig_2_11_copertura_fasi.png", altezza_cm = 7.5)
