# =============================================================================
# Codifica del file: UTF-8
# Autore: Fabio Frasci
# fig_1_12_rcf_maggiorazioni.R
# Figura 1.12 – Maggiorazioni da applicare alla stima di costo in base al rischio
# di sforamento accettato (reference class forecasting, Regno Unito).
# Dati: Flyvbjerg (2006), versione arXiv, p. 12 e Table 4, p. 24:
#   ferrovie:          40% (rischio 50%), 57% (rischio 20%), 68% (rischio 10%)
#   strade:            15% (rischio 50%), 32% (rischio 20%), 45% (rischio 10%)
#   ponti e gallerie:  23% (rischio 50%), 55% (rischio 20%); 10% non riportato
# L'asse orizzontale è in scala reale (dal 50% al 10% di rischio), così la
# pendenza mostra il costo di ogni punto di rischio in meno.
# =============================================================================

source("00_tema_tesi.R")

uplift <- data.frame(
  tipo    = rep(c("Ferrovie", "Strade", "Ponti e gallerie"), each = 3),
  rischio = rep(c(50, 20, 10), times = 3),
  valore  = c(40, 57, 68,  15, 32, 45,  23, 55, NA)
)
uplift <- uplift[!is.na(uplift$valore), ]
uplift$tipo <- factor(uplift$tipo, levels = c("Ferrovie", "Ponti e gallerie", "Strade"))

# posizione delle etichette dei valori: a sinistra al 50% di rischio,
# poi sopra per le ferrovie e sotto (a destra per ponti e gallerie) per le altre
uplift$hj <- ifelse(uplift$rischio == 50, 1.4,
             ifelse(uplift$tipo == "Ponti e gallerie", -0.25, 0.5))
uplift$vj <- ifelse(uplift$rischio == 50, 0.5,
             ifelse(uplift$tipo == "Ferrovie", -1, 1.9))

colori <- c("Ferrovie" = pal_tesi[["blu"]], "Ponti e gallerie" = pal_tesi[["ambra"]],
            "Strade" = pal_tesi[["verde"]])
# per le scritte l'ambra è troppo chiaro sul bianco: si usa una tonalità più scura
colori_testo <- c("Ferrovie" = pal_tesi[["blu"]], "Ponti e gallerie" = "#A87A1E",
                  "Strade" = pal_tesi[["verde"]])
uplift$col_txt <- colori_testo[as.character(uplift$tipo)]

etichette_x <- c("50%\n(50° percentile)", "20%\n(80° percentile)", "10%\n(90° percentile)")

g <- ggplot(uplift, aes(-rischio, valore, colour = tipo, group = tipo)) +
  geom_line(linewidth = 1.1) +
  geom_point(size = 3) +
  geom_text(aes(label = paste0(valore, "%"), hjust = hj, vjust = vj),
            colour = uplift$col_txt, family = font_tesi, size = 3.4,
            show.legend = FALSE) +
  scale_colour_manual(values = colori) +
  scale_x_continuous(breaks = -c(50, 20, 10), labels = etichette_x,
                     limits = c(-57, -6)) +
  scale_y_continuous(limits = c(0, 80), breaks = seq(0, 80, 20),
                     labels = function(x) paste0(x, "%")) +
  labs(x = "Rischio di sforamento accettato", y = "Maggiorazione della stima") +
  tema_tesi() +
  theme(legend.position = "bottom",
        legend.margin = margin(0, 0, 0, 0))

salva_figura(g, "fig_1_12_rcf_maggiorazioni.png", altezza_cm = 8, larghezza_cm = 13.779)
