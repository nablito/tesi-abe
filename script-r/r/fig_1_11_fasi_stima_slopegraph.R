# =============================================================================
# Codifica del file: UTF-8
# Autore: Fabio Frasci
# fig_1_11_fasi_stima_slopegraph.R
# Figura 1.11 – Fase del progetto in cui i diversi approcci producono la stima
# e tipo di risultato (slopegraph a tre assi: metodo, momento, risultato).
# Contenuti: EVM deterministico (Anbari, 2003; GAO, 2020), EVM bayesiano
# (Caron, Ruggeri e Merli, 2013), machine learning su dati EVM (Narbaev et al.,
# 2024; Ottaviani et al., 2025), ABE (questa tesi). Schema qualitativo.
# =============================================================================

source("00_tema_tesi.R")

# curva a S tra due punti
sig <- function(x0, y0, x1, y1, n = 60) {
  t <- seq(0, 1, length.out = n); s <- 3 * t^2 - 2 * t^3
  data.frame(x = x0 + (x1 - x0) * t, y = y0 + (y1 - y0) * s)
}

m <- data.frame(
  id = 1:4,
  metodo = c("ABE\n(questa tesi)", "EVM deterministico", "EVM bayesiano\n(Caron et al.)",
             "Machine learning\nsu dati EVM"),
  ym = c(4, 3, 2, 1), yt = c(3.1, 1.9, 1.9, 1.9), yo = c(4, 3, 2, 1),
  out = c("distribuzione, con prior\ndalla classe di progetti",
          "una sola stima\nal completamento (EAC)",
          "intervallo, con prior\ndal giudizio degli esperti",
          "stima più accurata,\nsui dati di avanzamento"),
  col = c(pal_tesi[["corallo"]], "#7d8592", pal_tesi[["ambra"]], pal_tesi[["verde"]])
)
curve <- do.call(rbind, lapply(1:4, function(i) rbind(
  cbind(sig(1, m$ym[i], 2, m$yt[i]), id = i, tratto = 1),
  cbind(sig(2, m$yt[i], 3, m$yo[i]), id = i, tratto = 2))))
curve$col <- m$col[curve$id]
momenti <- data.frame(x = 2, y = c(3.45, 1.5), t = c("prima dell’avvio", "durante l’esecuzione"),
                      c = c("#b5462e", "#000000"))

g <- ggplot() +
  annotate("segment", x = c(1, 2, 3), xend = c(1, 2, 3), y = 0.6, yend = 4.35,
           colour = "#D9DCE1", linetype = "dashed", linewidth = 0.4) +
  geom_path(data = curve, aes(x, y, group = interaction(id, tratto), colour = col),
            linewidth = 1.5, lineend = "round") +
  geom_point(data = m, aes(1, ym, colour = col), size = 2.6) +
  geom_point(data = m, aes(3, yo, colour = col), size = 2.6) +
  annotate("point", x = 2, y = c(3.1, 1.9), colour = c(pal_tesi[["corallo"]], "#555555"), size = 3) +
  geom_text(data = m, aes(0.95, ym, label = metodo, colour = col), hjust = 1,
            family = font_tesi, size = 2.7, lineheight = 0.85, fontface = "bold") +
  geom_text(data = m, aes(3.05, yo, label = out), hjust = 0, colour = "#000000",
            family = font_tesi, size = 2.7, lineheight = 0.85) +
  geom_label(data = momenti, aes(x, y, label = t, colour = c), family = font_tesi,
             size = 2.7, label.size = 0, fill = "white") +
  annotate("text", x = c(1, 2, 3), y = 4.62,
           label = c("Metodo", "Momento della stima", "Risultato"),
           family = font_tesi, size = 2.9, fontface = "bold", colour = "#000000") +
  scale_colour_identity() +
  scale_x_continuous(limits = c(0.2, 3.95), expand = expansion(0)) +
  scale_y_continuous(limits = c(0.6, 4.75), expand = expansion(0)) +
  theme_void(base_family = font_tesi) + theme(plot.margin = margin(2, 2, 2, 2))

salva_figura(g, "fig_1_11_fasi_stima_slopegraph.png", altezza_cm = 6.5, larghezza_cm = 14.536)
