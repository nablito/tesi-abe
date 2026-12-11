# =============================================================================
# Codifica del file: UTF-8
# fig_1_9_edimburgo.R
# Figura – Tram di Edimburgo: stime del 2004 e costo finale
# (milioni di sterline, valori nominali).
# Dati: Flyvbjerg (2008), p. 17: costo base 255; stima del promotore circa 320;
#       stima RCF al 50° percentile 357 (255 x 1,40) e all'80° percentile 400
#       (255 x 1,57). Love e Ahiaga-Dagbui (2018), p. 366: costo finale 776,
#       con tre anni di ritardo (estate 2014).
# =============================================================================

source("00_tema_tesi.R")

voci <- c("Costo base", "Stima del promotore", "RCF, 50° percentile",
          "RCF, 80° percentile", "Costo finale (2014)")
edi <- data.frame(
  voce   = factor(voci, levels = rev(voci)),
  valore = c(255, 320, 357, 400, 776),
  colore = c(pal_tesi[["grigio"]], pal_tesi[["ambra"]], pal_tesi[["verde"]],
             pal_tesi[["blu"]], pal_tesi[["corallo"]])
)
scarto <- round((776 / 400 - 1) * 100)   # differenza tra costo finale e P80

g <- ggplot(edi, aes(valore, voce)) +
  geom_segment(aes(x = 0, xend = valore, yend = voce, colour = colore),
               linewidth = 2.2) +
  geom_point(aes(colour = colore), size = 4) +
  geom_text(aes(label = num_it(valore)), hjust = -0.45, family = font_tesi,
            size = 3.6, colour = "#333333") +
  annotate("text", x = 588, y = 1.45, label = paste0("+", scarto, "% rispetto all’80° percentile"),
           family = font_tesi, size = 3.4, colour = pal_tesi[["corallo"]],
           fontface = "bold") +
  scale_colour_identity() +
  scale_x_continuous(limits = c(0, 880), breaks = seq(0, 800, 200),
                     labels = num_it, expand = expansion(mult = c(0, 0))) +
  labs(x = "Milioni di sterline", y = NULL) +
  tema_tesi() +
  theme(panel.grid.major.y = element_blank())

salva_figura(g, "fig_1_9_edimburgo.png", altezza_cm = 7)
