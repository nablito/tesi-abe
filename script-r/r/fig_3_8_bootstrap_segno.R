# =============================================================================
# Codifica del file: UTF-8
# Autore: Fabio Frasci
# fig_3_8_bootstrap_segno.R
# Figura 3.8 – La durata dei lavori pubblici: medie di θ in 2.000
# ricampionamenti bootstrap e medie senza le code.
# Dati: bootstrap_segno_durata_lavori_pubblici.csv (Nablito ABE v1.0-tesi,
# data/processed: le 2.000 medie ricampionate con reinserimento sui 69.342
# progetti del dataset intero) e bootstrap_riepilogo.csv (script
# conteggi_par_3_4.py, codice disponibile su richiesta: media osservata e
# medie senza i progetti con θ < −3 e con θ > 3, sullo stesso dataset).
# Curva: densità delle 2.000 medie (kernel gaussiano), espressa come numero di
# ricampionamenti per intervallo di 0,001, come l'istogramma precedente; sotto, un trattino per
# ogni media ricampionata. Linee verticali: zero (durata uguale al piano),
# media osservata, medie senza le due code.
# Pacchetti: ggplot2, scales
# =============================================================================

source("00_tema_tesi.R")
nero <- "#000000"

bs <- read.csv("bootstrap_segno_durata_lavori_pubblici.csv", encoding = "UTF-8")
names(bs)[1] <- "media"
rb <- read.csv("bootstrap_riepilogo.csv", encoding = "UTF-8")
num3 <- function(x) gsub("-", "−", sprintf("%+.3f", x)) |> (\(s) gsub("\\.", ",", s))()

d <- density(bs$media, n = 512)
dens <- data.frame(x = d$x, y = d$y * nrow(bs) * 0.001)   # ricampionamenti per intervallo di 0,001
S <- max(dens$y)
linee <- data.frame(
  x = c(0, rb$media_dataset, rb$media_senza_sopra_3, rb$media_senza_sotto_meno3),
  col = c(nero, pal_tesi[["blu"]], pal_tesi[["verde"]], "#C8891A"),
  lt = c("solid", "dashed", "dotted", "dotted"),
  etich = c("θ = 0\ndurata uguale al piano",
            paste0("media osservata\n", num3(rb$media_dataset)),
            paste0("senza θ > 3\n", num3(rb$media_senza_sopra_3)),
            paste0("senza θ < −3\n", num3(rb$media_senza_sotto_meno3))),
  y = S * c(1.32, 1.32, 0.62, 0.62),
  hj = c(0, 0, 1, 0), dx = c(0.0012, 0.0012, -0.0012, 0.0012))

g <- ggplot() +
  geom_area(data = dens, aes(x = x, y = y), fill = pal_tesi[["corallo"]], alpha = 0.35,
            colour = pal_tesi[["corallo"]], linewidth = 0.7) +
  geom_segment(data = bs, aes(x = media, xend = media, y = -0.10 * S, yend = -0.03 * S),
               colour = pal_tesi[["corallo"]], alpha = 0.35, linewidth = 0.25) +
  geom_segment(data = linee, aes(x = x, xend = x, y = -0.12 * S, yend = 1.45 * S, colour = col, linetype = lt),
               linewidth = 0.8) +
  geom_text(data = linee, aes(x = x + dx, y = y, label = etich, hjust = hj),
            vjust = 1, family = font_tesi, size = 3.2, colour = nero, lineheight = 0.9) +
  scale_colour_identity() + scale_linetype_identity() +
  scale_x_continuous(limits = c(-0.042, 0.042), breaks = seq(-0.04, 0.04, 0.01),
                     labels = function(x) gsub("-", "−", format(x, decimal.mark = ",", nsmall = 2))) +
  scale_y_continuous(limits = c(-0.13, 1.47) * S, breaks = seq(0, 300, 50), expand = expansion(0)) +
  labs(x = "Media di θ della durata dei lavori pubblici (2.000 ricampionamenti bootstrap)",
       y = "Ricampionamenti (per intervallo di 0,001)") +
  tema_tesi(base_size = 10.5) +
  theme(axis.title.y = element_text(size = 10), panel.grid.major.y = element_blank(),
        panel.grid.minor = element_blank(),
        axis.line.x = element_line(colour = nero, linewidth = 0.3),
        axis.ticks.x = element_line(colour = nero, linewidth = 0.3))

# in tesi: 13,89 x 9,78 cm
salva_figura(g, "fig_3_8_bootstrap_segno.png", altezza_cm = 9.512, larghezza_cm = 13.716)
