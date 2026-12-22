# =============================================================================
# Codifica del file: UTF-8
# Autore: Fabio Frasci
# fig_2_14_costo_previsto_raincloud.R
# Figura 2.14 – Il costo previsto nelle tre classi (scala logaritmica).
# Grafico «raincloud»: densità (sopra), scatola con i quartili e punti (sotto).
# Dati: Nablito ABE v1.0-tesi, data/processed/costo_previsto_per_classe.csv
# (dataset di lavoro intero, 1.359.176 progetti: classe e costo previsto,
# quota pubblica + quota privata, in euro). Densità e scatole usano tutti i
# progetti; i punti sono 150 progetti per classe estratti a caso (seme 2026),
# solo per dare un'idea della dispersione. L'asse va da 1 € a 100 milioni di
# euro: restano fuori dal riquadro 66 progetti (4 sotto 1 €, 62 sopra 100
# milioni), che entrano comunque nel calcolo.
# In tesi la figura ha il testo ingrandito del 10%: eseguire prima
# Sys.setenv(FIG_K = "1.1").
# Pacchetti: ggplot2, scales
# =============================================================================

source("00_tema_tesi.R")
nero <- "#000000"

costo <- read.csv("costo_previsto_per_classe.csv", encoding = "UTF-8")
names(costo)[1] <- "macro_classe"   # toglie l'eventuale BOM dal nome
costo <- costo[costo$costo_previsto > 0, ]
costo$lx <- log10(costo$costo_previsto)
cl <- data.frame(macro_classe = c("lavori_pubblici", "investimenti_privati_cofinanziati", "servizi"),
                 nome = c("Lavori pubblici", "Investimenti privati\ncofinanziati", "Servizi"),
                 y = c(3, 2, 1),
                 col = c(pal_tesi[["corallo"]], pal_tesi[["blu"]], pal_tesi[["verde"]]))
costo$y <- cl$y[match(costo$macro_classe, cl$macro_classe)]

# densità sulla scala logaritmica, con tutti i progetti
dens <- do.call(rbind, lapply(seq_len(nrow(cl)), function(i) {
  v <- costo$lx[costo$y == cl$y[i]]
  d <- density(v, bw = "nrd0", n = 512, from = 0, to = 8)
  out <- data.frame(y0 = cl$y[i], x = d$x, h = d$y / max(d$y) * 0.46, col = cl$col[i])
  out[out$h > 0.003, ]                               # niente linea piatta dove non ci sono dati
}))
# quartili e baffi (1,5 volte la distanza interquartile, entro i dati)
box <- do.call(rbind, lapply(seq_len(nrow(cl)), function(i) {
  v <- costo$lx[costo$y == cl$y[i]]
  q <- quantile(v, c(0.25, 0.5, 0.75)); iqr <- q[3] - q[1]
  data.frame(y = cl$y[i], q1 = q[1], me = q[2], q3 = q[3],
             lo = max(min(v), q[1] - 1.5 * iqr), hi = min(max(v), q[3] + 1.5 * iqr),
             mediana = median(costo$costo_previsto[costo$y == cl$y[i]]), col = cl$col[i])
}))
box$etich <- paste0("mediana: ", format(round(box$mediana), big.mark = ".", decimal.mark = ",",
                                        scientific = FALSE, trim = TRUE), " €")
# punti: un campione casuale per classe
set.seed(2026)
punti <- do.call(rbind, lapply(cl$y, function(k) {
  s <- costo[costo$y == k, ]; s <- s[sample(nrow(s), 150), ]
  s$yj <- k - 0.10 + runif(nrow(s), -0.09, 0.09); s
}))
punti$col <- cl$col[match(punti$y, cl$y)]

g <- ggplot() +
  # nuvola: densità sopra la linea della classe
  geom_ribbon(data = dens, aes(x = x, ymin = y0 + 0.02, ymax = y0 + 0.02 + h, group = y0,
                               fill = col, colour = col), alpha = 0.55, linewidth = 0.5) +
  # pioggia: i punti del campione
  geom_point(data = punti, aes(x = lx, y = yj, colour = col), size = 0.9, alpha = 0.45) +
  # scatola: baffi, rettangolo dei quartili, mediana
  geom_segment(data = box, aes(x = lo, xend = hi, y = y - 0.10, yend = y - 0.10),
               colour = nero, linewidth = 0.4) +
  geom_rect(data = box, aes(xmin = q1, xmax = q3, ymin = y - 0.17, ymax = y - 0.03, fill = col),
            colour = nero, linewidth = 0.4, alpha = 0.45) +
  geom_segment(data = box, aes(x = me, xend = me, y = y - 0.17, yend = y - 0.03),
               colour = nero, linewidth = 0.8) +
  # etichetta della mediana
  geom_segment(data = box, aes(x = me, xend = me, y = y - 0.17, yend = y - 0.27),
               colour = box$col, linewidth = 0.4) +
  geom_label(data = box, aes(x = me, y = y - 0.35, label = etich, colour = col),
             family = font_tesi, size = 3.1, fill = "white", linewidth = 0.35,
             label.r = unit(3, "pt"), label.padding = unit(2.5, "pt")) +
  scale_fill_identity() + scale_colour_identity() +
  scale_y_continuous(breaks = cl$y, labels = cl$nome, expand = expansion(add = 0)) +
  scale_x_continuous(breaks = 0:8, labels = c("1 €", "", "100 €", "", "10.000 €",
                                              "", "1 mln €", "", "100 mln €"),
                     expand = expansion(mult = 0.01)) +
  coord_cartesian(xlim = c(0, 8), ylim = c(0.52, 3.52), clip = "off") +
  labs(x = "Costo previsto (scala logaritmica)", y = NULL,
       caption = paste0("Densità e scatole (quartili e mediana, con baffi a 1,5 volte la distanza interquartile) usano tutti\n",
                        "i progetti. I punti sono 150 progetti per classe estratti a caso.")) +
  tema_tesi(base_size = 10) +
  theme(panel.grid.major.y = element_blank(), panel.grid.major.x = element_line(colour = "#E6E8EC"),
        axis.text.y = element_text(lineheight = 0.9, colour = nero),
        plot.caption = element_text(size = 8, colour = nero, hjust = 0, lineheight = 1, margin = margin(t = 4)),
        plot.caption.position = "plot", plot.margin = margin(8, 24, 6, 8))

salva_figura(g, "fig_2_14_costo_previsto_raincloud.png", altezza_cm = 9.305, larghezza_cm = 14.134)
