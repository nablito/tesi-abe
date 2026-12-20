# =============================================================================
# Codifica del file: UTF-8
# Autore: Fabio Frasci
# fig_1_5_curriculum.R
# Figura 1.5 – Il curriculum scolastico: stima del gruppo, progetti simili ed esito
# (Kahneman e Lovallo, 1993).
# Dati: Kahneman e Lovallo (1993), pp. 24-25:
#   stime dei membri del gruppo tra 18 e 30 mesi (approccio interno);
#   per i gruppi simili, circa il 40% rinuncia e chi completa impiega
#   da 7 a 10 anni (approccio esterno);
#   il progetto si conclude circa 8 anni dopo.
# =============================================================================

source("00_tema_tesi.R")

righe <- c("Stima del gruppo\n(approccio interno)",
           "Progetti simili completati\n(approccio esterno)",
           "Esito del progetto")
seg <- data.frame(
  riga   = factor(righe[1:2], levels = rev(righe)),
  da     = c(18, 7 * 12) / 12,
  a      = c(30, 10 * 12) / 12,
  colore = c(pal_tesi[["blu"]], pal_tesi[["verde"]]),
  testo  = c("18-30 mesi", "7-10 anni\nil 40% rinuncia")
)
esito <- data.frame(riga = factor(righe[3], levels = rev(righe)), anni = 8)

g <- ggplot() +
  geom_segment(data = seg, aes(x = da, xend = a, y = riga, yend = riga,
                               colour = colore),
               linewidth = 5, lineend = "butt") +
  geom_text(data = seg, aes(x = a, y = riga, label = testo, colour = colore),
            hjust = 0, nudge_x = 0.3, family = font_tesi, size = 3.1,
            lineheight = 0.9) +
  geom_vline(xintercept = 8, colour = pal_tesi[["corallo"]],
             linewidth = 0.6, linetype = "dashed") +
  geom_point(data = esito, aes(x = anni, y = riga),
             colour = pal_tesi[["corallo"]], size = 4) +
  geom_text(data = esito, aes(x = anni, y = riga, label = "circa 8 anni"),
            hjust = 0, nudge_x = 0.45, family = font_tesi, size = 3.1,
            colour = pal_tesi[["corallo"]], fontface = "bold") +
  scale_colour_identity() +
  scale_y_discrete(limits = rev(righe)) +
  scale_x_continuous(limits = c(0, 16.5), breaks = seq(0, 16, 2),
                     expand = expansion(mult = c(0, 0))) +
  labs(x = "Anni dal momento della stima", y = NULL) +
  tema_tesi(base_size = 10) +
  theme(panel.grid.major.y = element_blank(),
        axis.text.y = element_text(hjust = 0, lineheight = 0.9),
        plot.margin = margin(2, 8, 2, 4))

salva_figura(g, "fig_1_5_curriculum.png", altezza_cm = 4.3, larghezza_cm = 13.518)
