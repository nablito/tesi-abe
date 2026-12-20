# =============================================================================
# Codifica del file: UTF-8
# Autore: Fabio Frasci
# fig_1_4_tesi_studenti.R
# Figura 1.4 – Consegna della tesi di 33 studenti: giorni stimati ed effettivi.
# Dati: Buehler, Griffin e Ross (1994), Study 1, Table 1, p. 369 (medie):
#   giorni stimati: caso ottimistico 27,4; stima più probabile 33,9;
#   caso pessimistico 48,6; giorni effettivi 55,5;
#   studenti che consegnano entro la propria stima: 10,8%, 29,7%, 48,7%.
# Figura piccola (10 cm di larghezza), centrata nella pagina.
# =============================================================================

source("00_tema_tesi.R")

# numeri con un decimale e virgola
num1 <- label_number(accuracy = 0.1, big.mark = ".", decimal.mark = ",")

effettivi <- 55.5
stime <- data.frame(
  tipo   = c("Caso ottimistico", "Stima più probabile", "Caso pessimistico"),
  giorni = c(27.4, 33.9, 48.6),
  entro  = c(10.8, 29.7, 48.7)
)
# etichetta dell'asse: tipo di stima e quota di consegne entro la stima
stime$etichetta <- paste0(stime$tipo, "\nentro la stima: ",
                          num1(stime$entro), "%")
stime$etichetta <- factor(stime$etichetta, levels = rev(stime$etichetta))

g <- ggplot(stime, aes(y = etichetta)) +
  # distanza tra stima e durata effettiva
  geom_segment(aes(x = giorni, xend = effettivi, yend = etichetta),
               colour = pal_tesi[["corallo"]], linewidth = 1.6, alpha = 0.45) +
  geom_vline(xintercept = effettivi, colour = pal_tesi[["corallo"]],
             linewidth = 0.8, linetype = "dashed") +
  geom_point(aes(x = giorni), colour = pal_tesi[["blu"]], size = 3) +
  geom_text(aes(x = giorni, label = num1(giorni)),
            vjust = -1.1, family = font_tesi, size = 3.2,
            colour = pal_tesi[["blu"]]) +
  annotate("text", x = effettivi - 1, y = 3.62, hjust = 1,
           label = "durata effettiva: 55,5", family = font_tesi, size = 3.2,
           colour = pal_tesi[["corallo"]], fontface = "bold") +
  scale_x_continuous(limits = c(0, 60), breaks = seq(0, 60, 20),
                     expand = expansion(mult = c(0, 0.02))) +
  scale_y_discrete(expand = expansion(add = c(0.5, 0.75))) +
  labs(x = "Giorni per consegnare la tesi", y = NULL) +
  tema_tesi(base_size = 10) +
  theme(panel.grid.major.y = element_blank(),
        axis.text.y = element_text(hjust = 0, lineheight = 0.95),
        plot.margin = margin(4, 10, 4, 2))

salva_figura(g, "fig_1_4_tesi_studenti.png", altezza_cm = 6.3, larghezza_cm = 11.712)
