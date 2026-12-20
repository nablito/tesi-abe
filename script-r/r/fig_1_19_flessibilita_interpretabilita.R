# =============================================================================
# Codifica del file: UTF-8
# Autore: Fabio Frasci
# fig_1_19_flessibilita_interpretabilita.R
# Figura 1.19 – Flessibilità e interpretabilità di alcuni metodi di statistical
# learning, con la collocazione di ABE.
# Schema qualitativo ridisegnato da James et al. (2021), Figure 2.7, p. 25:
# al crescere della flessibilità di un metodo la sua interpretabilità tende a
# ridursi. La posizione di ABE (stimatore bayesiano Normal-Normal con due
# parametri per classe) è aggiunta nella tesi.
# =============================================================================

# In tesi questa figura ha il testo ingrandito del 10%: eseguire prima Sys.setenv(FIG_K = "1.1")
# (stessi pixel, testo più grande) e in tesi è tagliata di 1 px a destra.
source("00_tema_tesi.R")

metodi <- data.frame(
  nome = c("Selezione delle variabili,\nLASSO", "Minimi quadrati",
           "Modelli additivi generalizzati,\nalberi", "Bagging, boosting",
           "Macchine a vettori\ndi supporto", "Deep learning", "ABE"),
  x = c(0.08, 0.30, 0.55, 0.76, 0.62, 0.90, 0.18),
  y = c(0.93, 0.74, 0.57, 0.36, 0.21, 0.07, 0.80),
  tipo = c(rep("letteratura", 6), "abe")
)

g <- ggplot(metodi, aes(x, y)) +
  annotate("segment", x = 0.02, xend = 0.98, y = 0.98, yend = 0.04,
           colour = "#E6E8EC", linewidth = 6, lineend = "round") +
  geom_point(aes(colour = tipo, size = tipo)) +
  geom_text(data = metodi[metodi$tipo == "letteratura", ],
            aes(label = nome), hjust = 0, nudge_x = 0.025, family = font_tesi,
            size = 2.7, lineheight = 0.9, colour = pal_tesi[["blu"]]) +
  geom_text(data = metodi[metodi$tipo == "abe", ], aes(label = nome),
            hjust = 1, nudge_x = -0.03, family = font_tesi, size = 3,
            fontface = "bold", colour = pal_tesi[["corallo"]]) +
  scale_colour_manual(values = c(letteratura = pal_tesi[["blu"]], abe = pal_tesi[["corallo"]])) +
  scale_size_manual(values = c(letteratura = 1.8, abe = 3)) +
  scale_x_continuous(limits = c(0, 1.25), breaks = c(0.05, 0.95),
                     labels = c("bassa", "alta"), expand = expansion(0)) +
  scale_y_continuous(limits = c(0, 1.02), breaks = c(0.05, 0.95),
                     labels = c("bassa", "alta"), expand = expansion(0)) +
  labs(x = "Flessibilità", y = "Interpretabilità") +
  tema_tesi(base_size = 9.5) +
  theme(legend.position = "none", panel.grid.major = element_blank(),
        panel.border = element_rect(colour = "#C9CED6", fill = NA, linewidth = 0.4),
        plot.margin = margin(2, 4, 2, 2))

salva_figura(g, "fig_1_19_flessibilita_interpretabilita.png", altezza_cm = 4.6, larghezza_cm = 12.173)
