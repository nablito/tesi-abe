# =============================================================================
# Codifica del file: UTF-8
# Autore: Fabio Frasci
# fig_2_7_apprendimento.R
# Figura 2.7 – Senza e con apprendimento dai progetti conclusi.
# Schema del par. 2.1: oggi in Nablito PMC™ ogni progetto parte dalle stime del
# project manager e le lezioni restano testo; con ABE i progetti conclusi della
# stessa classe correggono la stima del progetto nuovo prima dell'avvio
# (media ponderata tra piano e classe, con il fattore di shrinkage B).
# =============================================================================

# In tesi questa figura ha il testo ingrandito del 10%: eseguire prima Sys.setenv(FIG_K = "1.1")
# (stessi pixel, testo più grande) e in tesi è tagliata di 7 px in alto.
source("00_tema_tesi.R")

blu <- pal_tesi[["blu"]]; verde <- pal_tesi[["verde"]]; corallo <- pal_tesi[["corallo"]]
grigio_testo <- "#000000"; grigio_linea <- "#8A939F"

# scatole: centro (x, y), semilarghezza w, semialtezza h
sc <- data.frame(
  x = c(2.05, 6.0, 9.95,   2.05, 6.0, 9.95,   2.05, 6.0, 9.95),
  y = c(6.75, 6.75, 6.75,  4.95, 4.95, 4.95,  1.85, 1.85, 1.85),
  w = c(1.65, 1.65, 1.65,  1.05, 1.05, 1.05,  1.45, 1.45, 1.45),
  h = c(0.62, 0.62, 0.62,  0.42, 0.42, 0.42,  0.78, 0.78, 0.78),
  testo = c("Progetto 1\nstime del project manager",
            "Progetto 2\nstime del project manager",
            "Progetto 3\nstime del project manager",
            "Lezioni\n(testo)", "Lezioni\n(testo)", "Lezioni\n(testo)",
            "Progetti conclusi\ndella stessa classe\npiano ed esito noti",
            "Classe di riferimento\nmedia e varianza\ndello scostamento",
            "Progetto nuovo\npiano corretto\nprima dell’avvio"),
  tipo = c(rep("oggi", 3), rep("lezioni", 3), rep("abe", 3))
)
riempi <- c(oggi = "#EAF0F7", lezioni = "#F3F4F6", abe = "#E3F3F1")
bordo  <- c(oggi = blu, lezioni = grigio_linea, abe = verde)

freccia <- function(x, y, xend, yend, col, lty = "solid", lw = 0.5)
  annotate("segment", x = x, y = y, xend = xend, yend = yend, colour = col,
           linetype = lty, linewidth = lw,
           arrow = arrow(length = unit(1.5, "mm"), type = "closed"))

g <- ggplot() +
  # fasce
  annotate("rect", xmin = 0.15, xmax = 11.85, ymin = 3.85, ymax = 8.35,
           fill = NA, colour = "#D5DAE1", linewidth = 0.4) +
  annotate("rect", xmin = 0.15, xmax = 11.85, ymin = 0.15, ymax = 3.65,
           fill = NA, colour = "#BFE3DE", linewidth = 0.4) +
  annotate("text", x = 0.35, y = 8.0, label = "Oggi in Nablito PMC™", hjust = 0,
           family = font_tesi, fontface = "bold", size = 3.1, colour = blu) +
  annotate("text", x = 11.65, y = 8.0, label = "ogni progetto riparte da zero", hjust = 1,
           family = font_tesi, fontface = "italic", size = 2.8, colour = grigio_testo) +
  annotate("text", x = 0.35, y = 3.3, label = "Con ABE", hjust = 0,
           family = font_tesi, fontface = "bold", size = 3.1, colour = verde) +
  # frecce del tempo tra i progetti di oggi
  freccia(2.05 + 1.65 + 0.06, 6.75, 6.0 - 1.65 - 0.06, 6.75, grigio_linea) +
  freccia(6.0 + 1.65 + 0.06, 6.75, 9.95 - 1.65 - 0.06, 6.75, grigio_linea) +
  # dal progetto alle sue lezioni
  freccia(2.05, 6.75 - 0.62 - 0.03, 2.05, 4.95 + 0.42 + 0.03, grigio_linea) +
  freccia(6.0, 6.75 - 0.62 - 0.03, 6.0, 4.95 + 0.42 + 0.03, grigio_linea) +
  freccia(9.95, 6.75 - 0.62 - 0.03, 9.95, 4.95 + 0.42 + 0.03, grigio_linea) +
  # le lezioni non arrivano alle stime del progetto successivo
  annotate("path", x = c(2.05 + 1.05 + 0.05, 4.62, 4.62), y = c(4.95, 4.95, 6.75 - 0.62 - 0.05),
           colour = corallo, linetype = "dashed", linewidth = 0.45) +
  annotate("path", x = c(6.0 + 1.05 + 0.05, 8.57, 8.57), y = c(4.95, 4.95, 6.75 - 0.62 - 0.05),
           colour = corallo, linetype = "dashed", linewidth = 0.45) +
  annotate("text", x = c(4.62, 8.57), y = 5.55, label = "\u00d7", family = font_tesi,
           fontface = "bold", size = 5.2, colour = corallo) +
  annotate("text", x = c(3.86, 7.81), y = 4.47, label = "non entrano\nnei calcoli",
           family = font_tesi, size = 2.45, lineheight = 0.9, colour = corallo) +
  # flusso con ABE
  freccia(2.05 + 1.45 + 0.06, 1.85, 6.0 - 1.45 - 0.06, 1.85, verde, lw = 0.6) +
  freccia(6.0 + 1.45 + 0.06, 1.85, 9.95 - 1.45 - 0.06, 1.85, verde, lw = 0.6) +
  annotate("text", x = 4.025, y = 2.83, label = "stima dai dati", family = font_tesi,
           size = 2.45, colour = verde) +
  annotate("text", x = 7.975, y = 2.95, label = "media ponderata\ncon il piano (peso B)", family = font_tesi,
           size = 2.45, lineheight = 0.9, colour = verde) +
  annotate("text", x = 6.0, y = 0.55,
           label = "Accuratezza verificata su progetti mai visti in fase di stima (par. 2.5)",
           family = font_tesi, size = 2.5, colour = grigio_testo) +
  # scatole
  geom_rect(data = sc, aes(xmin = x - w, xmax = x + w, ymin = y - h, ymax = y + h,
                           fill = tipo, colour = tipo), linewidth = 0.5) +
  geom_text(data = sc, aes(x = x, y = y, label = testo), family = font_tesi,
            size = 2.7, lineheight = 0.92, colour = grigio_testo) +
  scale_fill_manual(values = riempi) + scale_colour_manual(values = bordo) +
  coord_cartesian(xlim = c(0, 12), ylim = c(0, 8.5), expand = FALSE) +   # il disegno si allarga a tutta la larghezza del testo
  theme_void(base_family = font_tesi) +
  theme(legend.position = "none", plot.margin = margin(0, 0, 0, 0))

salva_figura(g, "fig_2_7_apprendimento.png", altezza_cm = 8.5, larghezza_cm = 12.302, taglia_sopra_px = 7)
