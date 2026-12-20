# =============================================================================
# Codifica del file: UTF-8
# Autore: Fabio Frasci
# fig_1_14_classe_per_analogia.R
# Figura 1.14 – Classe di riferimento costruita per analogia: le gallerie asiatiche
# stimate da quelle europee.
# Schema del metodo di Zani, Adey e Carroll (2024), p. 3: il peso al livello
# di probabilità p è il rapporto tra il valore della distribuzione degli
# scostamenti di costo delle strade asiatiche e quello delle strade europee;
# moltiplicato per il valore della distribuzione delle gallerie europee allo
# stesso livello p, approssima la distribuzione delle gallerie asiatiche.
# =============================================================================

source("00_tema_tesi.R")

scatole <- data.frame(
  x     = c(0.95, 3.05, 0.95, 3.05),
  y     = c(2, 2, 1, 1),
  testo = c("Strade europee\n(dati disponibili)", "Strade asiatiche\n(dati disponibili)",
            "Gallerie europee\n(dati disponibili)", "Gallerie asiatiche\n(stimate)"),
  nota  = c("noto", "noto", "noto", "stimato")
)
w <- 0.43; h <- 0.27

g <- ggplot() +
  geom_rect(data = scatole,
            aes(xmin = x - w, xmax = x + w, ymin = y - h, ymax = y + h,
                fill = nota, colour = nota, linetype = nota), linewidth = 0.6) +
  geom_text(data = scatole, aes(x = x, y = y, label = testo),
            family = font_tesi, size = 2.8, lineheight = 0.9, colour = "#000000") +
  annotate("segment", x = 0.95 + w + 0.05, xend = 3.05 - w - 0.05, y = 2, yend = 2,
           arrow = arrow(length = unit(1.6, "mm"), type = "closed"),
           colour = pal_tesi[["blu"]], linewidth = 0.5) +
  annotate("text", x = 2, y = 2.13, label = "peso = asiatiche / europee",
           family = font_tesi, size = 2.6, colour = pal_tesi[["blu"]]) +
  annotate("text", x = 2, y = 1.87, label = "(percentile per percentile)",
           family = font_tesi, size = 2.6, colour = pal_tesi[["blu"]]) +
  annotate("segment", x = 0.95 + w + 0.05, xend = 3.05 - w - 0.05, y = 1, yend = 1,
           arrow = arrow(length = unit(1.6, "mm"), type = "closed"),
           colour = pal_tesi[["corallo"]], linewidth = 0.5) +
  annotate("text", x = 2, y = 1.13, label = "× peso",
           family = font_tesi, size = 2.9, colour = pal_tesi[["corallo"]],
           fontface = "bold") +
  scale_fill_manual(values = c(noto = "#EAF0F7", stimato = "#FCEDE8")) +
  scale_colour_manual(values = c(noto = pal_tesi[["blu"]], stimato = pal_tesi[["corallo"]])) +
  scale_linetype_manual(values = c(noto = "solid", stimato = "dashed")) +
  coord_cartesian(xlim = c(0.48, 3.52), ylim = c(0.68, 2.32), expand = FALSE) +
  theme_void(base_family = font_tesi) +
  theme(legend.position = "none", plot.margin = margin(2, 2, 2, 2))

salva_figura(g, "fig_1_14_classe_per_analogia.png", altezza_cm = 4, larghezza_cm = 10.629)
