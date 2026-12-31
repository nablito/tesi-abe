# =============================================================================
# Codifica del file: UTF-8
# Autore: Fabio Frasci
# 00_tema_tesi.R
# Tema grafico e palette comuni a tutte le figure della tesi.
# Va eseguito (o richiamato con source) prima degli script delle figure.
# Pacchetti richiesti: ggplot2, scales
# =============================================================================

library(ggplot2)
library(scales)

# Palette della tesi: blu, verde acqua, ambra, corallo, grigio
pal_tesi <- c(
  blu    = "#1F3A5F",
  verde  = "#2A9D8F",
  ambra  = "#E9B44C",
  corallo = "#E76F51",
  grigio = "#C9CED6"
)

# Font: "serif" corrisponde a Times New Roman su Windows,
# coerente con il testo della tesi
font_tesi <- if ("Liberation Serif" %in% systemfonts::system_fonts()$family) "Liberation Serif" else "serif"
# (Liberation Serif ha le stesse metriche di Times New Roman: dove non c'è, "serif" è Times New Roman su Windows)

# Formattazione dei numeri all'italiana (virgola decimale, punto migliaia)
num_it <- label_number(big.mark = ".", decimal.mark = ",")

tema_tesi <- function(base_size = 11) {
  theme_minimal(base_size = base_size, base_family = font_tesi) +
    theme(
      plot.title       = element_blank(),   # il titolo va nella didascalia
      panel.grid.minor = element_blank(),
      panel.grid.major = element_line(colour = "#E6E8EC", linewidth = 0.4),
      axis.title       = element_text(colour = "#000000"),
      axis.title.x     = element_text(margin = margin(t = 7)),   # aria tra i valori dell'asse e il suo nome
      axis.title.y     = element_text(margin = margin(r = 7)),   # la stessa aria sull'asse verticale
      axis.text        = element_text(colour = "#000000"),
      legend.position  = "bottom",
      legend.title     = element_blank(),
      plot.margin      = margin(8, 12, 8, 8)
    )
}

# Salvataggio uniforme a 600 dpi (qualità di stampa): di norma larghezza pari alla gabbia del
# testo (13,5 cm = 21 cm - margini di 3 cm - rilegatura di 1,5 cm);
# le figure piccole con la didascalia a lato usano 8 cm
salva_figura <- function(grafico, nome_file, altezza_cm = 8.5,
                         larghezza_cm = 13.5, taglia_sopra_px = 0, rifila = TRUE) {
  k <- as.numeric(Sys.getenv("FIG_K", "1"))   # k > 1: testo più grande a parità di pixel
  ggsave(nome_file, grafico, width = larghezza_cm / k, height = altezza_cm / k,
         units = "cm", dpi = 600 * k, bg = "white")
  rifila_png(nome_file, taglia_sopra_px, rifila)
}

# Toglie le righe bianche in alto indicate e, con rifila = TRUE, le colonne bianche
# ai lati, lasciando un bordo di 10 pixel: in tesi la figura occupa così tutta la
# larghezza del testo (15 cm), dal margine sinistro al margine destro.
rifila_png <- function(nome_file, taglia_sopra_px = 0, rifila = TRUE, bordo_px = 10) {
  if (taglia_sopra_px == 0 && !rifila) return(invisible())
  k <- as.numeric(Sys.getenv("FIG_K", "1"))
  img <- png::readPNG(nome_file)
  if (taglia_sopra_px > 0) img <- img[-seq_len(taglia_sopra_px), , , drop = FALSE]
  if (rifila) {
    pieni <- which(!apply(img[, , 1:3, drop = FALSE] > 0.97, 2, all))
    da <- max(1, min(pieni) - bordo_px); a <- min(dim(img)[2], max(pieni) + bordo_px)
    img <- img[, da:a, , drop = FALSE]
  }
  png::writePNG(img, nome_file, dpi = 600 * k)
}
