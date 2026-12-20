# =============================================================================
# Codifica del file: UTF-8
# Autore: Fabio Frasci
# fig_1_9_calibrazione_bullet.R
# Figura 1.9 – Valori reali fuori dall'intervallo tra il 1° e il 99° percentile:
# quota attesa e osservata (bullet chart).
# Dati: Tversky e Kahneman (1974), p. 1129: il valore reale cade fuori
# dall'intervallo in circa il 30% dei problemi; con intervalli ben calibrati
# la quota attesa è il 2%. Le fasce grigie (0-5%, 5-15%, 15-40%) sono solo
# una scala visiva, senza significato statistico.
# =============================================================================

source("00_tema_tesi.R")
pc <- function(x) paste0(x, "%")

g <- ggplot() +
  annotate("rect", xmin = 0,  xmax = 5,  ymin = 0.62, ymax = 1.38, fill = "#E4E7EC") +
  annotate("rect", xmin = 5,  xmax = 15, ymin = 0.62, ymax = 1.38, fill = "#D2D7DE") +
  annotate("rect", xmin = 15, xmax = 40, ymin = 0.62, ymax = 1.38, fill = "#BFC5CE") +
  annotate("rect", xmin = 0, xmax = 30, ymin = 0.84, ymax = 1.16, fill = pal_tesi[["blu"]]) +
  annotate("rect", xmin = 1.7, xmax = 2.3, ymin = 0.70, ymax = 1.30, fill = pal_tesi[["corallo"]]) +
  annotate("text", x = 29.4, y = 1, label = "osservato: circa 30%", hjust = 1,
           family = font_tesi, size = 2.7, colour = "white", fontface = "bold") +
  annotate("text", x = 2.7, y = 1.5, label = "atteso: 2%", hjust = 0,
           family = font_tesi, size = 2.7, colour = "#b5462e", fontface = "bold") +
  scale_x_continuous(limits = c(0, 40), breaks = seq(0, 40, 5), labels = pc,
                     expand = expansion(0)) +
  scale_y_continuous(limits = c(0.55, 1.62), expand = expansion(0)) +
  labs(x = "Valori reali fuori dall’intervallo tra il 1° e il 99° percentile", y = NULL) +
  tema_tesi(base_size = 9) +
  theme(axis.text.y = element_blank(), panel.grid.major.y = element_blank(),
        panel.grid.major.x = element_line(colour = "#EDEFF2", linewidth = 0.3),
        plot.margin = margin(4, 10, 2, 8))

salva_figura(g, "fig_1_9_calibrazione_bullet.png", altezza_cm = 3.4, larghezza_cm = 13.152)
