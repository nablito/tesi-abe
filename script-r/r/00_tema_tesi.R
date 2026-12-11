# =============================================================================
# Codifica del file: UTF-8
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
font_tesi <- "serif"

# Formattazione dei numeri all'italiana (virgola decimale, punto migliaia)
num_it <- label_number(big.mark = ".", decimal.mark = ",")

tema_tesi <- function(base_size = 11) {
  theme_minimal(base_size = base_size, base_family = font_tesi) +
    theme(
      plot.title       = element_blank(),   # il titolo va nella didascalia
      panel.grid.minor = element_blank(),
      panel.grid.major = element_line(colour = "#E6E8EC", linewidth = 0.4),
      axis.title       = element_text(colour = "#333333"),
      axis.text        = element_text(colour = "#333333"),
      legend.position  = "bottom",
      legend.title     = element_blank(),
      plot.margin      = margin(8, 12, 8, 8)
    )
}

# Salvataggio uniforme a 600 dpi (qualità di stampa): di norma larghezza pari alla gabbia del
# testo (13,5 cm = 21 cm - margini di 3 cm - rilegatura di 1,5 cm);
# le figure piccole con la didascalia a lato usano 8 cm
salva_figura <- function(grafico, nome_file, altezza_cm = 8.5,
                         larghezza_cm = 13.5) {
  ggsave(nome_file, grafico, width = larghezza_cm, height = altezza_cm,
         units = "cm", dpi = 600, bg = "white")
}
