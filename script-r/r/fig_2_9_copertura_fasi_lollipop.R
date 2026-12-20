# =============================================================================
# Codifica del file: UTF-8
# Autore: Fabio Frasci
# fig_2_9_copertura_fasi_lollipop.R
# Figura 2.9 – Copertura delle date pianificate ed effettive, per fase.
# Grafico a lecca-lecca: una riga per fase, livello scelto evidenziato.
# Dati: Nablito ABE v1.0-tesi, file output_esplorazione.txt, sezione
# «Copertura date pianificate + effettive per fase» (dataset grezzo OpenCoesione,
# 1.855.230 progetti, dati al 30/04/2026). Valori riportati a mano dall'output.
# =============================================================================

source("00_tema_tesi.R")

copertura <- data.frame(
  fase = c("Stipula o attribuzione del finanziamento",
           "Progetto intero (livello di analisi scelto)",
           "Esecuzione", "Progettazione esecutiva", "Collaudo",
           "Progettazione definitiva", "Studio di fattibilità",
           "Progettazione preliminare", "Aggiudicazione della gara"),
  pct  = c(82.8, 80.0, 74.7, 4.1, 3.7, 3.6, 3.5, 3.5, 0.6)
)
copertura$fase   <- factor(copertura$fase, levels = rev(copertura$fase))
copertura$scelto <- grepl("^Progetto intero", copertura$fase)
copertura$etich  <- paste0(label_number(accuracy = 0.1, decimal.mark = ",")(copertura$pct), "%")

col_scelto <- pal_tesi[["blu"]]
col_altre  <- "#8C96A6"

g <- ggplot(copertura, aes(y = fase)) +
  geom_segment(aes(x = 0, xend = pct, yend = fase, colour = scelto),
               linewidth = 0.7) +
  # anello attorno al livello scelto
  geom_point(data = subset(copertura, scelto), aes(x = pct),
             shape = 21, size = 6.2, stroke = 0.6, fill = "white", colour = col_scelto) +
  geom_point(aes(x = pct, colour = scelto, size = scelto)) +
  geom_text(aes(x = pct + ifelse(scelto, 5.6, 3.4), label = etich,
                fontface = ifelse(scelto, "bold", "plain"),
                colour = ifelse(scelto, "etich_scelto", "etich_altre")),
            hjust = 0, family = font_tesi, size = 3.5) +
  scale_colour_manual(values = c(`TRUE` = col_scelto, `FALSE` = col_altre,
                                 etich_scelto = col_scelto, etich_altre = "#000000"),
                      guide = "none") +
  scale_size_manual(values = c(`TRUE` = 3.6, `FALSE` = 2.9), guide = "none") +
  scale_x_continuous(limits = c(0, 100), breaks = seq(0, 100, 25),
                     labels = function(x) paste0(x, "%"),
                     expand = expansion(mult = c(0.02, 0.03))) +
  labs(x = "Progetti con date pianificate ed effettive complete (%)", y = NULL) +
  tema_tesi() +
  theme(panel.grid.major.y = element_blank(),
        axis.line          = element_line(colour = "#000000", linewidth = 0.4),
        axis.ticks         = element_line(colour = "#000000", linewidth = 0.4),
        axis.ticks.length  = unit(2, "pt"),
        axis.text.y        = element_text(
          colour = ifelse(levels(copertura$fase) == "Progetto intero (livello di analisi scelto)",
                          col_scelto, "#000000"),
          face   = ifelse(levels(copertura$fase) == "Progetto intero (livello di analisi scelto)",
                          "bold", "plain")),
        axis.title.x = element_text(size = 10, hjust = 1, margin = margin(t = 4)),
        plot.margin = margin(6, 16, 4, 4))

# In tesi la figura è stampata a 13,75 cm con il testo ingrandito del 10%
# (Sys.setenv(FIG_K = "1.1") prima di eseguire lo script)
salva_figura(g, "fig_2_9_copertura_fasi_lollipop.png", altezza_cm = 9.263, larghezza_cm = 13.756)
