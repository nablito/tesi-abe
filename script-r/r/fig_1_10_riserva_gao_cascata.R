# =============================================================================
# Codifica del file: UTF-8
# Autore: Fabio Frasci
# fig_1_10_riserva_gao_cascata.R
# Figura 1.10 – Dalla stima puntuale al budget all'80% di confidenza: la riserva
# nell'esempio del GAO (asse interrotto). Grafico a cascata crescente.
# Dati: GAO (2020), p. 148 (Figure 15): stima puntuale 2,47 miliardi di dollari
# (circa 15% di confidenza); 50% di confidenza 2,61 miliardi (+140 milioni);
# 80% di confidenza 2,79 miliardi (+320 milioni in tutto).
# L'asse verticale parte da 2,40 miliardi: le due colonne intere (stima e
# budget) portano il segno di asse interrotto.
# =============================================================================

source("00_tema_tesi.R")

cs <- data.frame(
  x    = 1:4,
  voce = c("Stima\npuntuale", "Riserva\nfino al 50%", "Riserva\nfino all’80%", "Budget\nall’80%"),
  da   = c(2.40, 2.47, 2.61, 2.40),
  a    = c(2.47, 2.61, 2.79, 2.79),
  lab  = c("2,47 mld", "+140 mln", "+180 mln", "2,79 mld"),
  fill = c("#9fd8cf", "#f8b3a3", "#f8b3a3", "#9fd8cf"),
  pill = c(pal_tesi[["verde"]], pal_tesi[["corallo"]], pal_tesi[["corallo"]], pal_tesi[["verde"]])
)
collegamenti <- data.frame(x = 1:3, y = c(2.47, 2.61, 2.79))
interruzione <- data.frame(x = c(1, 1, 4, 4) - 0.31, xend = c(1, 1, 4, 4) + 0.31,
                           y = c(2.410, 2.420, 2.410, 2.420),
                           yend = c(2.426, 2.436, 2.426, 2.436))

g <- ggplot(cs) +
  geom_segment(data = collegamenti, aes(x = x + 0.28, xend = x + 0.72, y = y, yend = y),
               linetype = "dotted", colour = "#777777", linewidth = 0.35) +
  geom_rect(aes(xmin = x - 0.28, xmax = x + 0.28, ymin = da, ymax = a, fill = fill)) +
  geom_segment(data = interruzione, aes(x = x, xend = xend, y = y, yend = yend),
               colour = "white", linewidth = 1.1) +
  geom_label(aes(x = x, y = a + 0.032, label = lab, fill = pill), colour = "white",
             family = font_tesi, fontface = "bold", size = 2.6, label.size = 0,
             label.r = unit(0.25, "lines"), label.padding = unit(0.15, "lines")) +
  scale_fill_identity() +
  scale_x_continuous(breaks = 1:4, labels = cs$voce, expand = expansion(add = 0.45)) +
  scale_y_continuous(limits = c(2.40, 2.86), breaks = seq(2.4, 2.8, 0.1),
                     labels = label_number(accuracy = 0.01, decimal.mark = ","),
                     expand = expansion(0)) +
  labs(x = NULL, y = "Miliardi di dollari") +
  tema_tesi(base_size = 9) +
  theme(panel.grid.major.x = element_blank(),
        axis.text.x = element_text(lineheight = 0.85, size = 7.8),
        axis.title.y = element_text(size = 8), plot.margin = margin(2, 6, 2, 2))

salva_figura(g, "fig_1_10_riserva_gao_cascata.png", altezza_cm = 4.4, larghezza_cm = 11.635)
