# =============================================================================
# Codifica del file: UTF-8
# fig_3_6_bootstrap_segno.R
# Figura 3.6 – La durata dei lavori pubblici: medie di θ in 2.000
# ricampionamenti bootstrap e medie senza le code.
# Dati: bootstrap_segno_durata_lavori_pubblici.csv (Nablito ABE v1.0-tesi,
# data/processed: le 2.000 medie ricampionate con reinserimento sui 69.342
# progetti del dataset intero) e bootstrap_riepilogo.csv (script
# conteggi_par_3_4.py, cartella Claude\Conteggi_par_3.4: media osservata e
# medie senza i progetti con θ < −3 e con θ > 3, sullo stesso dataset).
# Linee verticali: zero, media osservata, medie senza le due code.
# =============================================================================

source("00_tema_tesi.R")

bs <- read.csv("bootstrap_segno_durata_lavori_pubblici.csv", encoding = "UTF-8")
names(bs)[1] <- "media"
rb <- read.csv("bootstrap_riepilogo.csv", encoding = "UTF-8")

segno <- function(x) {
  s <- formatC(abs(x), format = "f", digits = 3, decimal.mark = ",")
  ifelse(x < 0, paste0("−", s), paste0("+", s))
}
linee <- data.frame(
  x = c(0, rb$media_dataset, rb$media_senza_sotto_meno3, rb$media_senza_sopra_3),
  tipo = c("zero", "osservata", "coda", "coda"),
  testo = c("0", paste0("media osservata\n", segno(rb$media_dataset)),
            paste0("senza θ < −3\n", segno(rb$media_senza_sotto_meno3)),
            paste0("senza θ > 3\n", segno(rb$media_senza_sopra_3))),
  hj = c(0, 0, 1, 0),
  dx = c(0, 0.0012, -0.0012, 0.0012)
)

g <- ggplot(bs, aes(x = media)) +
  geom_histogram(binwidth = 0.001, boundary = 0, fill = pal_tesi[["corallo"]], colour = "white",
                 linewidth = 0.15) +
  geom_vline(data = linee, aes(xintercept = x, linetype = tipo), colour = "#555555", linewidth = 0.4,
             show.legend = FALSE) +
  geom_text(data = linee[linee$tipo != "zero", ], aes(x = x + dx, y = Inf, label = testo, hjust = hj),
            vjust = 1.15, family = font_tesi, size = 2.6, colour = "#333333", lineheight = 0.9) +
  scale_linetype_manual(values = c(zero = "solid", osservata = "dashed", coda = "dotted")) +
  scale_x_continuous(limits = c(-0.045, 0.045), breaks = seq(-0.04, 0.04, 0.02),
                     labels = function(b) sub("^-", "−", formatC(b, format = "f", digits = 2, decimal.mark = ","))) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.32))) +
  labs(x = "Media di θ della durata dei lavori pubblici (dataset intero, 69.342 progetti)",
       y = "Ricampionamenti") +
  tema_tesi(base_size = 10)

salva_figura(g, "fig_3_6_bootstrap_segno.png", altezza_cm = 6.4)
