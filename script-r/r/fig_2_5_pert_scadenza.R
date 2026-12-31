# =============================================================================
# Codifica del file: UTF-8
# Autore: Fabio Frasci
# fig_2_5_pert_scadenza.R
# Figura 2.5 – (a) Distribuzione PERT dell'attività A del progetto d'esempio
# «Lavori di ristrutturazione casa» (5, 10 e 20 giorni); (b) probabilità di
# completare il progetto entro una data durata, con le sole stime e con il
# registro dei rischi.
# (a) Beta-PERT con peso 4 sul valore più probabile, come nel modulo
#     core/estimation.py di Nablito PMC 1.0.5: alfa = 1 + 4 (m - a) / (b - a),
#     beta = 1 + 4 (b - m) / (b - a), media = (a + 4m + b) / 6.
# (b) Durate totali di 10.000 iterazioni del motore di simulazione di
#     Nablito PMC 1.0.5 (seed 1, modalità «Percorso critico (CPM)», rischio
#     sistemico compreso), lette dal file fig_2_5_simulazione.csv.
# Pacchetti richiesti: ggplot2, scales (grid fa parte di R)
# =============================================================================

source("00_tema_tesi.R")
library(grid)

num2 <- label_number(accuracy = 0.01, decimal.mark = ",")
pct1 <- label_percent(accuracy = 0.1, decimal.mark = ",")

# ---------------------------------------------------------------- (a) PERT di A
a <- 5; m <- 10; b <- 20
alfa <- 1 + 4 * (m - a) / (b - a)
beta <- 1 + 4 * (b - m) / (b - a)
media <- (a + 4 * m + b) / 6
p_oltre <- 1 - pbeta((m - a) / (b - a), alfa, beta)   # probabilità di superare 10

x <- seq(a, b, length.out = 600)
dens <- data.frame(x = x, d = dbeta((x - a) / (b - a), alfa, beta) / (b - a))
altezza <- max(dens$d)

g_a <- ggplot(dens, aes(x, d)) +
  geom_area(data = subset(dens, x >= m), fill = pal_tesi[["corallo"]], alpha = 0.22) +
  geom_line(colour = pal_tesi[["blu"]], linewidth = 1.1) +
  annotate("segment", x = m, xend = m, y = 0, yend = altezza * 1.04,
           colour = pal_tesi[["blu"]], linetype = "dashed", linewidth = 0.5) +
  annotate("segment", x = media, xend = media, y = 0, yend = altezza * 1.04,
           colour = pal_tesi[["corallo"]], linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = m - 0.3, y = altezza * 1.16, hjust = 1, lineheight = 0.9,
           family = font_tesi, size = 3.2, colour = pal_tesi[["blu"]],
           label = "più probabile\n10") +
  annotate("text", x = media + 0.3, y = altezza * 1.16, hjust = 0, lineheight = 0.9,
           family = font_tesi, size = 3.2, colour = pal_tesi[["corallo"]],
           label = paste0("media\n", num2(media))) +
  # la scritta sta nel bianco a destra della curva, con un richiamo all'area colorata
  annotate("segment", x = 15.3, xend = 12.9, y = altezza * 0.70, yend = altezza * 0.42,
           colour = "#000000", linewidth = 0.3) +
  annotate("point", x = 12.9, y = altezza * 0.42, colour = "#000000", size = 0.9) +
  annotate("text", x = 14.3, y = altezza * 0.84, hjust = 0, lineheight = 0.9,
           family = font_tesi, size = 3.2, colour = "#000000",
           label = paste0("oltre 10 giorni\nnel ", round(p_oltre * 100), "% dei casi")) +
  scale_x_continuous(breaks = c(5, 10, 15, 20)) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.32))) +
  labs(x = "Durata dell’attività A (giorni)", y = "Densità di probabilità", tag = "(a)") +
  tema_tesi() +
  theme(axis.text.y = element_blank(), panel.grid.major.y = element_blank(),
        plot.tag = element_text(family = font_tesi, size = 11),
        plot.tag.position = c(0.02, 0.98))

# ---------------------------------------------------------------- (b) scadenza di 26 giorni
sim <- read.csv("fig_2_5_simulazione.csv")
etichette <- c(solo_stime = "Solo stime", con_registro = "Con registro dei rischi")
colori <- c("Solo stime" = pal_tesi[["blu"]], "Con registro dei rischi" = pal_tesi[["corallo"]])
sim$serie <- factor(etichette[sim$scenario], levels = etichette)

griglia <- seq(18, 50, by = 0.05)
cdf <- do.call(rbind, lapply(levels(sim$serie), function(s) {
  F <- ecdf(sim$durata[sim$serie == s])
  data.frame(x = griglia, p = F(griglia), serie = s)
}))
cdf$serie <- factor(cdf$serie, levels = etichette)

scadenza <- 26
p26 <- sapply(levels(sim$serie), function(s) mean(sim$durata[sim$serie == s] <= scadenza))
punti <- data.frame(x = scadenza, p = p26, serie = factor(names(p26), levels = etichette))
print(round(p26, 4))   # 0,2056 e 0,0744 con seed 1

# etichette dirette sulle curve: «Solo stime» a sinistra della sua curva al 97%,
# «Con registro dei rischi» a destra della sua al 15%
livelli <- c(0.97, 0.15)
nomi <- do.call(rbind, lapply(seq_along(levels(sim$serie)), function(i) {
  s <- levels(sim$serie)[i]
  data.frame(x = quantile(sim$durata[sim$serie == s], livelli[i]), p = livelli[i], serie = s)
}))
nomi$serie <- factor(nomi$serie, levels = etichette)
nomi$hj <- c(1.2, -0.08)
punti$hj <- c(1.15, -0.2)
punti$vj <- c(-0.5, 1.4)

g_b <- ggplot(cdf, aes(x, p, colour = serie)) +
  annotate("segment", x = scadenza, xend = scadenza, y = 0, yend = 0.9,
           colour = "#777777", linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = scadenza - 0.5, y = 0.625, hjust = 1, lineheight = 0.9,
           family = font_tesi, size = 3.2, colour = "#000000", label = "piano\n26 giorni") +
  geom_line(linewidth = 1.1) +
  geom_point(data = punti, size = 2.4) +
  geom_text(data = punti, aes(label = pct1(p), hjust = hj, vjust = vj),
            family = font_tesi, size = 3.2, show.legend = FALSE) +
  geom_text(data = nomi, aes(label = serie, hjust = hj), family = font_tesi,
            size = 3.2, show.legend = FALSE) +
  scale_colour_manual(values = colori, guide = "none") +
  scale_x_continuous(breaks = seq(20, 50, 5)) +
  scale_y_continuous(labels = label_percent(decimal.mark = ","), breaks = seq(0, 1, 0.25),
                     limits = c(0, 1)) +
  coord_cartesian(xlim = c(19, 48)) +
  labs(x = "Durata del progetto (giorni)", y = "Probabilità cumulata", tag = "(b)") +
  tema_tesi() +
  theme(plot.tag = element_text(family = font_tesi, size = 11),
        plot.tag.position = c(0.02, 0.98))

# ---------------------------------------------------------------- salvataggio (due pannelli)
png("fig_2_5_pert_scadenza.png", width = 13.900, height = 6.4, units = "cm", res = 600, bg = "white")
grid.newpage()
pushViewport(viewport(layout = grid.layout(1, 2)))
print(g_a, vp = viewport(layout.pos.row = 1, layout.pos.col = 1))
print(g_b, vp = viewport(layout.pos.row = 1, layout.pos.col = 2))
invisible(dev.off())
rifila_png("fig_2_5_pert_scadenza.png")   # toglie il bianco ai lati: in tesi larga 15 cm
