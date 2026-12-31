# =============================================================================
# Codifica del file: UTF-8
# Autore: Fabio Frasci
# fig_1_3_concentrazione.R
# Figura 1.3 – Concentrazione dello sforamento di costo in 836 progetti
# australiani.
# Dati: Love e Ahiaga-Dagbui (2018), pp. 364-365, che riprendono Terrill e
# Danks (2016): il 17% dei progetti genera il 90% dello sforamento complessivo.
# La fonte riporta solo questo punto: la curva unisce con segmenti i soli
# valori noti (0,0), (17,90), (100,100) ed è quindi illustrativa.
# =============================================================================

source("00_tema_tesi.R")

punti_noti <- data.frame(
  progetti    = c(0, 17, 100),   # % cumulata dei progetti (dal maggiore sforamento)
  sforamento  = c(0, 90, 100)    # % cumulata dello sforamento
)

g <- ggplot(punti_noti, aes(progetti, sforamento)) +
  # riferimento: sforamento distribuito in modo uniforme tra i progetti
  annotate("segment", x = 0, y = 0, xend = 100, yend = 100, linetype = "dashed",
           colour = pal_tesi[["grigio"]], linewidth = 0.8) +
  geom_area(fill = pal_tesi[["corallo"]], alpha = 0.18) +
  geom_line(colour = pal_tesi[["corallo"]], linewidth = 1.2) +
  # evidenzia il punto riportato dalla fonte
  geom_segment(aes(x = 17, xend = 17, y = 0, yend = 90),
               linetype = "dotted", colour = pal_tesi[["blu"]]) +
  geom_segment(aes(x = 0, xend = 17, y = 90, yend = 90),
               linetype = "dotted", colour = pal_tesi[["blu"]]) +
  geom_point(data = punti_noti[2, ], size = 3.5, colour = pal_tesi[["blu"]]) +
  annotate("label", x = 21, y = 78, hjust = 0, family = font_tesi, size = 3.6,
           label = "Il 17% dei progetti genera\nil 90% dello sforamento",
           fill = "white", label.size = 0.3, colour = pal_tesi[["blu"]]) +
  annotate("text", x = 60, y = 52, angle = 0, hjust = 0, family = font_tesi, size = 3.3,
           colour = "#000000", label = "Distribuzione uniforme") +
  scale_x_continuous(labels = function(x) paste0(x, "%"), limits = c(0, 100),
                     expand = expansion(mult = c(0, 0.02))) +
  scale_y_continuous(labels = function(x) paste0(x, "%"), limits = c(0, 100),
                     expand = expansion(mult = c(0, 0.02))) +
  labs(x = "Quota cumulata dei progetti (dal maggiore sforamento)",
       y = "Quota cumulata dello sforamento") +
  tema_tesi()

salva_figura(g, "fig_1_3_concentrazione.png", altezza_cm = 8.2, larghezza_cm = 13.696)
