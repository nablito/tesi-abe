# =============================================================================
# Codifica del file: UTF-8
# Autore: Fabio Frasci
# fig_1_1_esiti_progetti.R
# Figura 1.1 – Esiti di circa 16.000 grandi progetti (grafico a quadratini).
# Dati: Flyvbjerg e Gardner (2023), pp. 2-3 della versione degli autori:
#   - rispettano tempi, costi e benefici attesi:  0,5%
#   - rispettano tempi e costi:                   8,5% (di cui 0,5% sopra)
#   - gli altri (91,5%) sforano i tempi, i costi o entrambi
#   - quindi le tre categorie senza sovrapposizioni sono 0,5% / 8,0% / 91,5%
# Ogni quadratino vale lo 0,5% dei progetti (200 quadratini: 20 colonne x 10 righe).
# =============================================================================

source("00_tema_tesi.R")

categorie <- data.frame(
  esito = c("Tempi, costi e benefici",
            "Solo tempi e costi",
            "Fuori tempi o costi"),
  quota = c(0.5, 8.0, 91.5)               # percentuali
)
categorie$n <- categorie$quota / 0.5      # numero di quadratini
stopifnot(sum(categorie$n) == 200)

# Griglia 20 colonne x 10 righe, riempita per righe dall'alto
quadratini <- data.frame(
  id    = 1:200,
  esito = rep(categorie$esito, times = categorie$n)
)
quadratini$colonna <- (quadratini$id - 1) %% 20 + 1
quadratini$riga    <- 10 - (quadratini$id - 1) %/% 20

etichette <- paste0(categorie$esito, " (", num_it(categorie$quota), "%)")
names(etichette) <- categorie$esito
quadratini$esito <- factor(quadratini$esito, levels = categorie$esito)

g <- ggplot(quadratini, aes(colonna, riga, fill = esito)) +
  geom_tile(colour = "white", linewidth = 0.8) +
  scale_fill_manual(
    values = c(pal_tesi[["corallo"]], pal_tesi[["ambra"]], pal_tesi[["blu"]]),
    labels = etichette
  ) +
  coord_equal() +
  tema_tesi() +
  theme(axis.text = element_blank(), axis.title.x = element_blank(), axis.title.y = element_blank(),
        panel.grid.major = element_blank(),
        legend.position = "right",
        legend.key.size = unit(0.45, "cm"),
        legend.text = element_text(size = 10)) +
  guides(fill = guide_legend(ncol = 1))

salva_figura(g, "fig_1_1_esiti_progetti.png", altezza_cm = 4.4, larghezza_cm = 15.320)
