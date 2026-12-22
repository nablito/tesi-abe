# =============================================================================
# Codifica del file: UTF-8
# Autore: Fabio Frasci
# fig_2_15_classi_settori.R
# Figura 2.15 – Le tre classi di riferimento e i loro settori. In alto, tutto il
# dataset di lavoro (1.359.176 progetti conclusi, dati OpenCoesione al
# 30/04/2026): ogni rettangolo ha un'area proporzionale al numero di progetti.
# In basso, i lavori pubblici ingranditi, con i loro settori.
# Dati: fig_2_15_classi_settori.csv, conteggio per classe (natura CUP) e
# settore CUP dopo i filtri di Nablito ABE (par. 2.2).
# Pacchetti richiesti: ggplot2, scales, treemapify
# =============================================================================

source("00_tema_tesi.R")
library(treemapify)

d <- read.csv("fig_2_15_classi_settori.csv", stringsAsFactors = FALSE)

nomi_classi <- c(investimenti_privati_cofinanziati = "Investimenti privati cofinanziati",
                 servizi = "Servizi", lavori_pubblici = "Lavori pubblici")
nomi_settori <- c(
  "ISTRUZIONE, FORMAZIONE E SOSTEGNI PER IL MERCATO DEL LAVORO" = "Istruzione, formazione e lavoro",
  "OPERE, IMPIANTI ED ATTREZZATURE PER ATTIVITA' PRODUTTIVE, E LA RICERCA E L'IMPRESA SOCIALE" =
    "Opere e impianti per attività produttive",
  "SERVIZI ALLE IMPRESE" = "Servizi alle imprese",
  "RICERCA SVILUPPO TECNOLOGICO ED INNOVAZIONE" = "Ricerca e innovazione",
  "INFRASTRUTTURE SOCIALI" = "Infrastrutture sociali",
  "SERVIZI PER LA P.A. E PER LA COLLETTIVITA'" = "Servizi per la pubblica amministrazione e la collettività",
  "INFRASTRUTTURE DEL SETTORE ENERGETICO" = "Infrastrutture energetiche",
  "INFRASTRUTTURE AMBIENTALI E RISORSE IDRICHE" = "Infrastrutture ambientali e idriche",
  "INFRASTRUTTURE DI TRASPORTO" = "Infrastrutture di trasporto",
  "INFRASTRUTTURE PER L'ATTREZZATURA DI AREE PRODUTTIVE" = "Aree produttive",
  "INFRASTRUTTURE PER TELECOMUNICAZIONI E TECNOLOGIE INFORMATICHE" = "Telecomunicazioni e informatica",
  "NON INDICATO" = "Non indicato")
colori_classi <- c(investimenti_privati_cofinanziati = pal_tesi[["blu"]],
                   servizi = pal_tesi[["verde"]], lavori_pubblici = pal_tesi[["corallo"]])

pct <- function(x) paste0(formatC(100 * x, format = "f", digits = 1, decimal.mark = ","), "%")
num <- function(x) formatC(x, format = "d", big.mark = ".", decimal.mark = ",")

totale <- sum(d$progetti)
d$classe_n <- ave(d$progetti, d$classe, FUN = sum)
d$quota_classe <- d$progetti / d$classe_n
d$rango <- ave(-d$progetti, d$classe, FUN = function(x) rank(x, ties.method = "first"))

# sfumature: il settore più grande ha il colore pieno della classe, gli altri schiariscono
schiarisci <- function(col, t) { v <- col2rgb(col) / 255; v <- v + (1 - v) * t; rgb(v[1], v[2], v[3]) }
d$riempimento <- mapply(function(cl, r) if (r == 1) colori_classi[[cl]] else
                          schiarisci(colori_classi[[cl]], min(0.12 + 0.16 * (r - 1), 0.82)),
                        d$classe, d$rango)
# testo bianco solo sui fondi scuri: il colore pieno della classe e il secondo settore degli investimenti (blu)
d$testo_col <- ifelse(d$rango == 1 | (d$rango == 2 & d$classe == "investimenti_privati_cofinanziati"),
                      "white", "#000000")
d$etichetta <- paste0(nomi_settori[d$settore], "\n", pct(d$quota_classe))
d$gruppo <- paste0(nomi_classi[d$classe], "\n", num(d$classe_n), " progetti (", pct(d$classe_n / totale), ")")
# nel riquadro piccolo dei lavori pubblici basta il numero: il dettaglio è nel pannello ingrandito
n_lp <- sum(d$progetti[d$classe == "lavori_pubblici"])
d$gruppo[d$classe == "lavori_pubblici"] <- paste0("Lavori pubblici\n", num(n_lp), " (", pct(n_lp / totale), ")")
d$gruppo <- factor(d$gruppo, levels = unique(d$gruppo[order(-d$classe_n)]))

# ---- in alto: tutto il dataset di lavoro ----
dm <- d
dm$etichetta[dm$progetti < 3000 | dm$classe == "lavori_pubblici"] <- ""   # i lavori pubblici si leggono sotto
g_tutto <- ggplot(dm, aes(area = progetti, subgroup = gruppo, fill = riempimento, label = etichetta)) +
  geom_treemap(colour = "white", size = 0.6, start = "topleft") +
  geom_treemap_subgroup_border(colour = "white", size = 3.2, start = "topleft") +
  geom_treemap_text(aes(colour = testo_col), family = font_tesi, place = "bottomleft",
                    padding.x = grid::unit(1.6, "mm"), padding.y = grid::unit(1.6, "mm"),
                    size = 8.5, min.size = 6, reflow = TRUE, grow = FALSE, start = "topleft",
                    lineheight = 0.92) +
  geom_treemap_subgroup_text(family = font_tesi, fontface = "bold", place = "topleft",
                             colour = "white", size = 10.5, min.size = 7, reflow = TRUE,
                             grow = FALSE, start = "topleft", lineheight = 0.95,
                             padding.x = grid::unit(1.8, "mm"), padding.y = grid::unit(1.5, "mm")) +
  scale_fill_identity() + scale_colour_identity() +
  theme_void(base_family = font_tesi) + theme(plot.margin = margin(0, 0, 0, 0))

# ---- in basso: i lavori pubblici ingranditi ----
dl <- d[d$classe == "lavori_pubblici", ]
dl$etichetta[dl$progetti < 3000] <- ""
g_lavori <- ggplot(dl, aes(area = progetti, fill = riempimento, label = etichetta)) +
  geom_treemap(colour = "white", size = 0.6, start = "topleft") +
  geom_treemap_text(aes(colour = testo_col), family = font_tesi, place = "bottomleft",
                    padding.x = grid::unit(1.6, "mm"), padding.y = grid::unit(1.6, "mm"),
                    size = 8.5, min.size = 6, reflow = TRUE, grow = FALSE, start = "topleft",
                    lineheight = 0.92) +
  scale_fill_identity() + scale_colour_identity() +
  theme_void(base_family = font_tesi) + theme(plot.margin = margin(0, 0, 0, 0))

# riquadro dei lavori pubblici nella mappa in alto (coordinate da 0 a 1 del pannello)
xy <- treemapify::treemapify(dm, area = "progetti", subgroup = "gruppo", start = "topleft")
lp <- xy[grepl("^Lavori pubblici", xy$gruppo), ]
box <- c(min(lp$xmin), max(lp$xmax), min(lp$ymin), max(lp$ymax))

# ---- composizione: misure in cm ----
L <- 13.5; h_tutto <- 10.3; h_spazio <- 1.15; h_lavori <- 4.15
m_sopra <- 0.0762   # piccolo margine bianco in alto, come nella figura in tesi
H <- h_tutto + h_spazio + h_lavori + m_sopra
png("fig_2_15_classi_settori.png", width = L, height = H, units = "cm", res = 600, type = "cairo", bg = "white")
grid::grid.newpage()
vp_tutto  <- grid::viewport(x = 0, y = (h_lavori + h_spazio) / H, width = 1, height = h_tutto / H, just = c(0, 0))
vp_lavori <- grid::viewport(x = 0, y = 0, width = 1, height = h_lavori / H, just = c(0, 0))
print(g_tutto, vp = vp_tutto); print(g_lavori, vp = vp_lavori)
# riquadro dei lavori pubblici in alto e pannello ingrandito in basso, entrambi bordati di corallo
y_top_lavori <- h_lavori / H; y_box <- (h_lavori + h_spazio + box[3] * h_tutto) / H
grid::grid.rect(x = box[1], y = y_box, width = box[2] - box[1], height = (box[4] - box[3]) * h_tutto / H,
                just = c(0, 0), gp = grid::gpar(col = pal_tesi[["corallo"]], fill = NA, lwd = 1.6))
grid::grid.text(paste0("Lavori pubblici ingranditi: ", num(sum(dl$progetti)), " progetti, ",
                       pct(sum(dl$progetti) / totale), " del totale"),
                x = 0.012, y = (h_lavori + 0.5 * h_spazio) / H, just = c(0, 0.5),
                gp = grid::gpar(fontfamily = font_tesi, fontface = "bold", fontsize = 9.5,
                                col = pal_tesi[["corallo"]]))
grid::grid.rect(x = 0, y = 0, width = 1, height = h_lavori / H, just = c(0, 0),
                gp = grid::gpar(col = pal_tesi[["corallo"]], fill = NA, lwd = 1.6))
invisible(dev.off())
