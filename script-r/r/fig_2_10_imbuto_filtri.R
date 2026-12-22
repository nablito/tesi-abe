# =============================================================================
# Codifica del file: UTF-8
# Autore: Fabio Frasci
# fig_2_10_imbuto_filtri.R
# Figura 2.10 – Dal dataset grezzo al dataset di lavoro: i filtri.
# Imbuto a quattro livelli con le righe scartate da ogni filtro e, in basso,
# la composizione del dataset di lavoro nelle tre classi (larghezze proporzionali).
# Dati: Nablito ABE v1.0-tesi, data/processed/tabella_pipeline_filtri.csv
# (righe dopo ogni filtro) e, per le classi, docs/METODOLOGIA_LOG.md,
# «Filtri applicati» (confermate da un conteggio dell'autore).
# Il campione da 9.000 righe, solo per i test, non compare.
# Pacchetti: ggplot2, scales, ggforce
# =============================================================================

source("00_tema_tesi.R")
library(ggforce)

imb <- read.csv("tabella_pipeline_filtri.csv", encoding = "UTF-8")
imb <- imb[imb$step != "campione_finale", ]
tot <- imb$n_righe[1]
imb$nome <- c("Dataset grezzo", "Date e costi validi", "Coerenza temporale", "Dataset di lavoro")
S <- 0.95                                         # scala orizzontale dell'imbuto
imb$w    <- S * imb$n_righe / tot                 # larghezza proporzionale
imb$y    <- c(4.15, 2.95, 1.75, 0.55)             # centro di ogni livello
imb$fill <- c("#8796AD", "#5E6F8A", "#3F516D", pal_tesi[["blu"]])
h <- 0.62                                         # altezza dei riquadri

num  <- label_number(big.mark = ".", decimal.mark = ",")
pct1 <- function(x) label_number(accuracy = 0.1, decimal.mark = ",")(x)

# riquadri arrotondati (un poligono per livello)
riq <- do.call(rbind, lapply(seq_len(nrow(imb)), function(i) with(imb[i, ],
  data.frame(id = i, x = c(-w, w, w, -w) / 2, y = c(y + h/2, y + h/2, y - h/2, y - h/2)))))

# raccordi a imbuto tra un livello e il successivo
racc <- do.call(rbind, lapply(1:(nrow(imb) - 1), function(i) {
  a <- imb[i, ]; b <- imb[i + 1, ]
  g0 <- 0.05                                      # bianco tra riquadro e raccordo
  t <- seq(0, 1, length.out = 60); s <- 1 - (1 - t)^2.5
  yy <- (a$y - h/2 - g0) - t * ((a$y - h/2 - g0) - (b$y + h/2 + g0))
  xr <- a$w/2 - s * (a$w/2 - b$w/2)
  data.frame(id = i, x = c(xr, rev(-xr)), y = c(yy, rev(yy)))
}))

# scarti: frecce e riquadri a destra
sc <- data.frame(
  y0  = imb$y[-nrow(imb)] - h/2 - 0.07,
  y1  = imb$y[-1] + 0.05,
  x0  = imb$w[-nrow(imb)] / 2 - 0.02,
  n   = -diff(imb$n_righe),
  testo = c("Date o costi non validi", "Fine prima dell’inizio", "Altre nature del progetto"))
sc$p    <- sc$n / tot * 100
sc$riga1 <- paste0("− ", num(sc$n), " (−", pct1(sc$p), "%)")
xp <- 0.83                                        # centro dei riquadri degli scarti
sc$yp <- (sc$y0 + sc$y1) / 2
riq_sc <- do.call(rbind, lapply(seq_len(nrow(sc)), function(i)
  data.frame(id = i, x = xp + c(-0.25, 0.25, 0.25, -0.25),
             y = sc$yp[i] + c(0.26, 0.26, -0.26, -0.26))))

# classi del dataset di lavoro: barra a tutta larghezza, segmenti proporzionali
cl <- data.frame(classe = c("Lavori pubblici", "Investimenti privati cofinanziati", "Servizi"),
                 n = c(70796, 710610, 577770),
                 fill = c(pal_tesi[["corallo"]], pal_tesi[["blu"]], pal_tesi[["verde"]]))
cl$q    <- cl$n / sum(cl$n)
cl$xmax <- S * (-0.5 + cumsum(cl$q)); cl$xmin <- cl$xmax - S * cl$q
yc <- -1.0; hc <- 0.78
riq_cl <- do.call(rbind, lapply(seq_len(nrow(cl)), function(i)
  data.frame(id = i, x = c(cl$xmin[i], cl$xmax[i], cl$xmax[i], cl$xmin[i]),
             y = yc + c(hc/2, hc/2, -hc/2, -hc/2))))
cl$nome_cl <- c("Lavori pubblici", "Investimenti privati\ncofinanziati", "Servizi")
cl$etich <- paste0(num(cl$n), " (", pct1(cl$q * 100), "%)")

# parentesi dal dataset di lavoro alla barra delle classi
wl <- imb$w[nrow(imb)]; yb <- imb$y[nrow(imb)] - h/2
parentesi <- data.frame(x = c(-wl/2 + 0.02, -S/2, S/2, wl/2 - 0.02),
                        y = c(yb - 0.04, yc + hc/2 + 0.06, yc + hc/2 + 0.06, yb - 0.04))

g <- ggplot() +
  geom_shape(data = racc, aes(x, y, group = id), fill = "#E1E6ED", colour = NA) +
  geom_shape(data = riq[riq$id == 1, ], aes(x, y), fill = imb$fill[1], radius = unit(2.2, "pt")) +
  geom_shape(data = riq[riq$id == 2, ], aes(x, y), fill = imb$fill[2], radius = unit(2.2, "pt")) +
  geom_shape(data = riq[riq$id == 3, ], aes(x, y), fill = imb$fill[3], radius = unit(2.2, "pt")) +
  geom_shape(data = riq[riq$id == 4, ], aes(x, y), fill = imb$fill[4], radius = unit(2.2, "pt")) +
  geom_text(data = imb, aes(x = 0, y = y + 0.12, label = nome), colour = "white",
            fontface = "bold", family = font_tesi, size = 3.7) +
  geom_text(data = imb, aes(x = 0, y = y - 0.15,
                            label = paste0(num(n_righe), " progetti (", pct1(pct_su_totale), "%)")),
            colour = "white", family = font_tesi, size = 3.3) +
  geom_curve(data = sc, aes(x = x0, y = y0, xend = xp - 0.265, yend = yp),
             curvature = 0.5, ncp = 25, angle = 90, linewidth = 1.2, lineend = "round",
             colour = pal_tesi[["corallo"]],
             arrow = arrow(length = unit(6, "pt"), angle = 25, type = "closed")) +
  geom_shape(data = riq_sc, aes(x, y, group = id), fill = "#FCEDE8",
             colour = pal_tesi[["corallo"]], linewidth = 0.4, radius = unit(3, "pt")) +
  geom_text(data = sc, aes(x = xp, y = yp + 0.1, label = riga1), colour = "#B5462E",
            fontface = "bold", family = font_tesi, size = 3.3) +
  geom_text(data = sc, aes(x = xp, y = yp - 0.12, label = testo), colour = "#000000",
            family = font_tesi, size = 3.2) +
  geom_path(data = parentesi, aes(x, y), colour = pal_tesi[["blu"]], linewidth = 0.45) +
  geom_shape(data = riq_cl[riq_cl$id == 1, ], aes(x, y), fill = cl$fill[1]) +
  geom_shape(data = riq_cl[riq_cl$id == 2, ], aes(x, y), fill = cl$fill[2]) +
  geom_shape(data = riq_cl[riq_cl$id == 3, ], aes(x, y), fill = cl$fill[3]) +
  # etichette delle classi: dentro i segmenti larghi, fuori per i lavori pubblici
  geom_text(data = cl[2:3, ], aes(x = (xmin + xmax) / 2, y = yc + 0.1, label = nome_cl),
            colour = "white", fontface = "bold", family = font_tesi, size = 3.4, lineheight = 0.9) +
  geom_text(data = cl[2:3, ], aes(x = (xmin + xmax) / 2, y = yc - 0.24, label = etich),
            colour = "white", family = font_tesi, size = 3.2) +
  geom_text(data = cl[1, ], aes(x = xmin - 0.02, y = yc + 0.12, label = classe),
            colour = "#B5462E", fontface = "bold", family = font_tesi, size = 3.4, hjust = 1) +
  geom_text(data = cl[1, ], aes(x = xmin - 0.02, y = yc - 0.15, label = etich),
            colour = "#000000", family = font_tesi, size = 3.2, hjust = 1) +
  coord_cartesian(xlim = c(-0.84, 1.09), ylim = c(yc - hc/2 - 0.05, imb$y[1] + h/2 + 0.05),
                  expand = FALSE, clip = "off") +
  theme_void(base_family = font_tesi) +
  theme(plot.margin = margin(4, 4, 4, 4))

salva_figura(g, "fig_2_10_imbuto_filtri.png", altezza_cm = 9.255, larghezza_cm = 13.540)
