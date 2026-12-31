# =============================================================================
# Codifica del file: UTF-8
# Autore: Fabio Frasci
# fig_3_5_peso_coda_mape.R
# Figura 3.5 – Il costo sul test: (a) la quota di progetti con costo effettivo
# quasi nullo e degli errori che producono; (b) il MAPE della stima naive con e
# senza questi progetti.
# Dati: peso_code_sul_mape.csv, prodotto dallo script conteggi_par_3_3.py
# (codice disponibile su richiesta), che usa le funzioni di Nablito ABE
# v1.0-tesi senza modificarle e riproduce le metriche ufficiali del test.
# Righe della stima naive. (a) Quota dei progetti del test con θ < −3 (costo
# effettivo sotto il 5% del previsto), per classe e in totale; sopra ogni riga
# la quota della somma degli errori percentuali assoluti che quei progetti
# producono. (b) MAPE con e senza quei progetti, su scala logaritmica, con i
# colori di (a); la linea tratteggiata è il totale.
# Pacchetti: ggplot2, scales, patchwork
# =============================================================================

source("00_tema_tesi.R")
library(patchwork)
nero <- "#000000"

pc <- read.csv("peso_code_sul_mape.csv", encoding = "UTF-8")
names(pc)[1] <- "macro_classe"
pc <- pc[pc$metodo == "naive", ]
info <- data.frame(macro_classe = c("lavori_pubblici", "investimenti_privati_cofinanziati", "servizi", "TOTALE"),
                   nome = c("Lavori pubblici", "Investimenti privati\ncofinanziati", "Servizi", "Totale"),
                   col = c(pal_tesi[["corallo"]], pal_tesi[["blu"]], pal_tesi[["verde"]], "#5B6573"),
                   y = 4:1)
pc <- merge(pc, info, by = "macro_classe")
num <- function(x, acc = 0.1) label_number(accuracy = acc, decimal.mark = ",", big.mark = ".")(x)

# (a) quota di progetti con θ < −3; sopra ogni riga la quota della somma degli errori
ga <- ggplot(pc, aes(y = y)) +
  geom_segment(aes(x = 0, xend = quota_progetti_pct, yend = y, colour = col), linewidth = 1.1) +
  geom_point(aes(x = quota_progetti_pct, colour = col), size = 2.8) +
  geom_text(aes(x = 0, y = y + 0.36, label = paste0(num(quota_progetti_pct, 0.01), "% dei progetti, ",
                                                    num(quota_somma_ape_pct), "% degli errori")),
            hjust = 0, family = font_tesi, size = 2.8, colour = nero) +
  scale_colour_identity() +
  coord_cartesian(clip = "off") +
  scale_y_continuous(breaks = info$y, labels = info$nome, expand = expansion(add = c(0.35, 0.6))) +
  scale_x_continuous(limits = c(0, 0.5), breaks = seq(0, 0.5, 0.1),
                     labels = function(x) paste0(num(x), "%"), expand = expansion(mult = c(0, 0.03))) +
  labs(title = "(a) Progetti con θ < −3\n", x = "Quota dei progetti del test", y = NULL) +
  tema_tesi(base_size = 10) +
  theme(panel.grid.major.y = element_blank(), panel.grid.minor = element_blank(),
        axis.text.y = element_text(lineheight = 0.9, colour = nero),
        plot.title = element_text(size = 10, colour = nero, hjust = 0, margin = margin(b = 4)),
        plot.title.position = "plot")

# (b) MAPE con e senza quei progetti
lung <- rbind(data.frame(pc[, c("nome", "col", "macro_classe")], x = 1, mape = pc$mape),
              data.frame(pc[, c("nome", "col", "macro_classe")], x = 2, mape = pc$mape_senza))
lung$tot <- lung$macro_classe == "TOTALE"
sx <- lung[lung$x == 1, ]; dx <- lung[lung$x == 2, ]
# posizione delle etichette: distanziate quando i punti sono vicini, con un trattino che le collega
sx$ly <- c(lavori_pubblici = 640, investimenti_privati_cofinanziati = 900, servizi = 43, TOTALE = 410)[sx$macro_classe]
dx$ly <- c(lavori_pubblici = 24, investimenti_privati_cofinanziati = 42, servizi = 18.3, TOTALE = 31.5)[dx$macro_classe]

gb <- ggplot(lung, aes(x = x, y = mape, group = nome, colour = col)) +
  geom_line(aes(linetype = tot), linewidth = 1.0) +
  geom_point(size = 2.6) +
  geom_segment(data = sx, aes(x = 0.97, xend = 0.86, y = mape, yend = ly), linewidth = 0.3) +
  geom_segment(data = dx, aes(x = 2.03, xend = 2.14, y = mape, yend = ly), linewidth = 0.3) +
  geom_text(data = sx, aes(x = 0.84, y = ly, label = paste0(num(mape), "%")),
            hjust = 1, family = font_tesi, size = 3.1, colour = nero) +
  geom_text(data = dx, aes(x = 2.16, y = ly, label = paste0(num(mape), "%")),
            hjust = 0, family = font_tesi, size = 3.1, colour = nero) +
  scale_colour_identity() +
  scale_linetype_manual(values = c(`FALSE` = "solid", `TRUE` = "22"), guide = "none") +
  scale_y_log10(breaks = c(20, 50, 100, 200, 500, 1000), labels = function(x) paste0(num(x, 1), "%")) +
  scale_x_continuous(breaks = 1:2, labels = c("con θ < −3", "senza θ < −3"),
                     expand = expansion(add = c(0.75, 0.55))) +
  coord_cartesian(ylim = c(16, 1100)) +
  labs(title = "(b) MAPE della stima naive\n(scala logaritmica)", x = NULL, y = NULL) +
  tema_tesi(base_size = 10) +
  theme(panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(),
        axis.text.x = element_text(colour = nero), axis.title.y = element_text(size = 9),
        plot.title = element_text(size = 10, colour = nero, hjust = 0, margin = margin(b = 4)),
        plot.title.position = "plot")

g <- (ga | plot_spacer() | gb) + plot_layout(widths = c(1, 0.12, 1))

salva_figura(g, "fig_3_5_peso_coda_mape.png", altezza_cm = 7.599, larghezza_cm = 14.508)
