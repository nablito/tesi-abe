# =============================================================================
# Codifica del file: UTF-8
# Autore: Fabio Frasci
# fig_2_16_divisione_dati.R
# Figura 2.16 – La divisione del dataset di lavoro: train, validazione e test.
# Schema senza dati da leggere: le dimensioni degli insiemi sono quelle della
# Tabella 2.5 (Nablito ABE v1.0-tesi, docs/METODOLOGIA_LOG.md, sezione
# «Validazione a tre vie»; divisione casuale dentro ogni classe, seed 20260918).
# =============================================================================

source("00_tema_tesi.R")

parti <- data.frame(
  x0 = c(0, 60, 80), x1 = c(60, 80, 100),
  nome = c("Train", "Validazione", "Test"),
  quota = c("60% · 815.506 progetti", "20% · 271.835", "20% · 271.835"),
  uso = c("stima della prior di ABE\n(par. 2.4)",
          "calibrazione di σ²\n(par. 2.5)",
          "valutazione finale,\nusata una sola volta"),
  colore = c(pal_tesi[["blu"]], pal_tesi[["ambra"]], pal_tesi[["corallo"]]),
  testo = c("white", "#1F1F1F", "white")
)
parti$centro <- (parti$x0 + parti$x1) / 2

g <- ggplot() +
  # parentesi sopra train e validazione: l'insieme della baseline di classe
  annotate("segment", x = 0.4, xend = 79.6, y = 3.35, yend = 3.35, colour = "#555555", linewidth = 0.4) +
  annotate("segment", x = 0.4, xend = 0.4, y = 3.35, yend = 3.15, colour = "#555555", linewidth = 0.4) +
  annotate("segment", x = 79.6, xend = 79.6, y = 3.35, yend = 3.15, colour = "#555555", linewidth = 0.4) +
  annotate("text", x = 40, y = 3.62, family = font_tesi, size = 3, colour = "#000000",
           label = "train + validazione (1.087.341 progetti): stima della baseline di classe") +
  # la barra divisa in tre insiemi
  geom_rect(data = parti, aes(xmin = x0, xmax = x1, ymin = 2, ymax = 3), fill = parti$colore,
            colour = "white", linewidth = 0.8) +
  geom_text(data = parti, aes(x = centro, y = 2.66, label = nome), colour = parti$testo,
            family = font_tesi, fontface = "bold", size = 3.3) +
  geom_text(data = parti, aes(x = centro, y = 2.3, label = quota), colour = parti$testo,
            family = font_tesi, size = 2.7) +
  # sotto ogni insieme il suo compito
  geom_text(data = parti, aes(x = centro, y = 1.85, label = uso), family = font_tesi,
            size = 2.8, colour = "#000000", lineheight = 0.95, vjust = 1) +
  scale_x_continuous(limits = c(-1, 101), expand = c(0, 0)) +
  scale_y_continuous(limits = c(1.05, 3.85), expand = c(0, 0)) +
  theme_void(base_family = font_tesi)

# Testo ingrandito come in tesi: eseguire con Sys.setenv(FIG_K = "1.2")
salva_figura(g, "fig_2_16_divisione_dati.png", altezza_cm = 4.4, larghezza_cm = 13.747)
