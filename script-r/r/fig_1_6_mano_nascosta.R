# =============================================================================
# Codifica del file: UTF-8
# Autore: Fabio Frasci
# fig_1_6_mano_nascosta.R
# Figura 1.6 – Costi e benefici effettivi rispetto alle stime in 2.062 grandi opere.
# (rapporto medio per tipo di opera).
# Dati: Flyvbjerg e Sunstein (2016), Table 1, p. 16: rapporto medio tra
# valore effettivo e stimato (A/E), in termini reali; per il totale la media
# ponderata (1,39 per i costi, 0,90 per i benefici).
# =============================================================================

source("00_tema_tesi.R")

num2 <- label_number(accuracy = 0.01, decimal.mark = ",")

tipi <- c("Dighe", "Autobus a transito rapido", "Ferrovie", "Gallerie",
          "Centrali elettriche", "Edifici", "Ponti", "Strade", "Totale")
opere <- data.frame(
  tipo     = factor(tipi, levels = rev(tipi)),
  costi    = c(1.96, 1.41, 1.40, 1.36, 1.36, 1.36, 1.32, 1.24, 1.39),
  benefici = c(0.89, 0.42, 0.66, 0.81, 0.94, 0.99, 0.96, 0.96, 0.90)
)
lunghe <- rbind(
  data.frame(tipo = opere$tipo, voce = "Costi",
             valore = opere$costi),
  data.frame(tipo = opere$tipo, voce = "Benefici",
             valore = opere$benefici)
)
lunghe$voce <- factor(lunghe$voce, levels = c("Costi",
                                              "Benefici"))

g <- ggplot(opere, aes(y = tipo)) +
  annotate("rect", xmin = -Inf, xmax = Inf, ymin = 0.5, ymax = 1.5,
           fill = "#F1F2F4") +
  geom_vline(xintercept = 1, colour = "#666666", linewidth = 0.5,
             linetype = "dashed") +
  annotate("text", x = 1.03, y = 9.95, label = "come previsto", hjust = 0,
           family = font_tesi, size = 2.7, colour = "#000000") +
  geom_segment(aes(x = benefici, xend = costi, yend = tipo),
               colour = pal_tesi[["grigio"]], linewidth = 1.1) +
  geom_point(data = lunghe, aes(x = valore, colour = voce), size = 2.4) +
  geom_text(aes(x = costi, label = num2(costi)), hjust = 0, nudge_x = 0.04,
            family = font_tesi, size = 2.7, colour = pal_tesi[["corallo"]]) +
  geom_text(aes(x = benefici, label = num2(benefici)), hjust = 1,
            nudge_x = -0.04, family = font_tesi, size = 2.7,
            colour = pal_tesi[["blu"]]) +
  scale_colour_manual(values = c(pal_tesi[["corallo"]], pal_tesi[["blu"]])) +
  scale_x_continuous(limits = c(0.2, 2.2), breaks = seq(0.4, 2, 0.4),
                     labels = num_it) +
  scale_y_discrete(expand = expansion(add = c(0.6, 1.3))) +
  labs(x = "Rapporto tra valore effettivo e stimato", y = NULL) +
  tema_tesi(base_size = 9) +
  theme(panel.grid.major.y = element_blank(),
        axis.text.y = element_text(hjust = 0),
        legend.margin = margin(0, 0, 0, 0),
        legend.box.spacing = unit(2, "pt"),
        plot.margin = margin(2, 6, 2, 2))

salva_figura(g, "fig_1_6_mano_nascosta.png", altezza_cm = 5.9, larghezza_cm = 10.648)
