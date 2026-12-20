# =============================================================================
# Codifica del file: UTF-8
# Autore: Fabio Frasci
# fig_3_3_curva_calibrazione.R
# Figura 3.3 – Il costo dei lavori pubblici: MdAPE e PRED(25) sulla
# validazione al variare del peso B.
# Dati: curva_calibrazione.csv, prodotto dallo script
# verifica_criterio_calibrazione.py (cartella Conteggi_par_3.2), che
# usa le funzioni di Nablito ABE v1.0-tesi senza modificarle: stesso
# caricamento, stessa divisione dei dati (seed 20260918), stessa prior sul
# train, stessa griglia di 13 rapporti σ²/τ₀² (da 0,001 a 1.000).
# Si usano le righe dei lavori pubblici, costo, validazione (14.159 progetti).
# Il peso è B = r/(1 + r), con r il rapporto della griglia; l'asse
# orizzontale è in scala logaritmica di r ed è etichettato con B.
# La linea tratteggiata segna il rapporto scelto da ABE con il criterio
# MdAPE (r = 0,3, B = 23,1%).
# =============================================================================

source("00_tema_tesi.R")

cc <- read.csv("curva_calibrazione.csv", encoding = "UTF-8")
names(cc)[1] <- "macro_classe"
cc <- cc[cc$macro_classe == "lavori_pubblici" & cc$metrica == "costo" &
           cc$insieme == "validazione", ]

pannelli <- c("MdAPE (più basso è meglio)", "PRED(25) (più alto è meglio)")
dati <- rbind(
  data.frame(pannello = pannelli[1], r = cc$rapporto, valore = cc$mdape),
  data.frame(pannello = pannelli[2], r = cc$rapporto, valore = cc$pred25)
)
dati$pannello <- factor(dati$pannello, levels = pannelli)
dati$scelto <- abs(dati$r - 0.3) < 1e-9

etichetta_B <- function(r) {
  b <- 100 * r / (1 + r)
  paste0(format(round(b, 1), decimal.mark = ",", drop0trailing = TRUE), "%")
}
scelta <- data.frame(pannello = factor(pannelli[1], levels = pannelli),
                     x = 0.3, y = 6.9, testo = "scelta di ABE\nB = 23,1%")

g <- ggplot(dati, aes(x = r, y = valore)) +
  geom_vline(xintercept = 0.3, linetype = "dashed", colour = "#8A8F98", linewidth = 0.35) +
  geom_line(colour = pal_tesi[["blu"]], linewidth = 0.7) +
  geom_point(aes(fill = scelto, size = scelto), shape = 21, colour = pal_tesi[["blu"]], stroke = 0.5) +
  geom_text(data = scelta, aes(x = x, y = y, label = testo), inherit.aes = FALSE,
            family = font_tesi, size = 2.7, colour = "#000000", hjust = 1.08, lineheight = 0.95) +
  scale_fill_manual(values = c(`FALSE` = "white", `TRUE` = pal_tesi[["corallo"]]), guide = "none") +
  scale_size_manual(values = c(`FALSE` = 1.4, `TRUE` = 2.4), guide = "none") +
  scale_x_log10(breaks = c(0.001, 0.01, 0.1, 1, 10, 1000), labels = etichetta_B) +
  scale_y_continuous(labels = function(b) paste0(format(b, decimal.mark = ",", drop0trailing = TRUE), "%")) +
  facet_wrap(~ pannello, ncol = 2, scales = "free_y") +
  labs(x = "Peso B dato alla classe (scala logaritmica del rapporto σ²/τ₀²)", y = NULL) +
  tema_tesi(base_size = 10) +
  theme(panel.spacing.x = unit(0.6, "cm"))

salva_figura(g, "fig_3_3_curva_calibrazione.png", altezza_cm = 6.6, larghezza_cm = 13.435)
