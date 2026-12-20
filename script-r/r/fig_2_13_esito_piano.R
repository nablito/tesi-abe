# =============================================================================
# Codifica del file: UTF-8
# Autore: Fabio Frasci
# fig_2_13_esito_piano.R
# Figura 2.13 – Esito rispetto al piano, per classe: costo e durata.
# Barre al 100% per classe; le quote piccole sono indicate con una freccia.
# Dati: Nablito ABE v1.0-tesi, data/processed/audit_previsto_effettivo.csv
# (src/data/audit_previsto_effettivo.py, dataset di lavoro intero, 1.359.176
# progetti; la durata sui 1.150.298 progetti con durata pianificata > 0).
# Pacchetti: ggplot2, scales
# =============================================================================

source("00_tema_tesi.R")
nero <- "#000000"

audit <- read.csv("audit_previsto_effettivo.csv", encoding = "UTF-8")
audit <- audit[audit$macro_classe != "TOTALE", ]
nomi <- c(lavori_pubblici = "Lavori pubblici",
          investimenti_privati_cofinanziati = "Investimenti\nprivati\ncofinanziati",
          servizi = "Servizi")
esiti <- c("Sopra il piano", "Uguale al piano", "Sotto il piano")
lungo <- rbind(
  data.frame(classe = nomi[audit$macro_classe], grandezza = "Costo",
             esito = rep(esiti, each = nrow(audit)),
             pct = c(audit$pct_costo_eff_maggiore_previsto, audit$pct_costo_eff_uguale_previsto,
                     audit$pct_costo_eff_minore_previsto)),
  data.frame(classe = nomi[audit$macro_classe], grandezza = "Durata",
             esito = rep(esiti, each = nrow(audit)),
             pct = c(audit$pct_durata_eff_maggiore_pianificata, audit$pct_durata_eff_uguale_pianificata,
                     audit$pct_durata_eff_minore_pianificata)))
lungo$y <- c("Lavori pubblici" = 3, "Investimenti\nprivati\ncofinanziati" = 2, "Servizi" = 1)[lungo$classe]
lungo$esito <- factor(lungo$esito, levels = esiti)
lungo <- lungo[order(lungo$grandezza, lungo$y, lungo$esito), ]
lungo$xmax <- ave(lungo$pct, lungo$grandezza, lungo$y, FUN = cumsum)
lungo$xmin <- lungo$xmax - lungo$pct
lungo$xc   <- (lungo$xmin + lungo$xmax) / 2
fmt <- function(p) paste0(ifelse(p < 0.1, label_number(accuracy = 0.01, decimal.mark = ",")(p),
                                 label_number(accuracy = 0.1, decimal.mark = ",")(p)), "%")
hb <- 0.31

grandi  <- lungo[lungo$pct >= 5, ]
piccole <- lungo[lungo$pct <  5, ]                  # le quote «sopra il piano» del costo

g <- ggplot(lungo) +
  geom_rect(aes(xmin = xmin, xmax = xmax, ymin = y - hb, ymax = y + hb, fill = esito)) +
  geom_text(data = grandi, aes(x = xc, y = y, label = fmt(pct),
                               colour = esito == "Uguale al piano"),
            family = font_tesi, size = 3.4, show.legend = FALSE) +
  scale_colour_manual(values = c(`TRUE` = nero, `FALSE` = "white"), guide = "none") +
  geom_segment(data = piccole, aes(x = 9, y = y + hb + 0.14, xend = xmax + 0.6, yend = y + 0.05),
               linewidth = 0.35, colour = nero,
               arrow = arrow(length = unit(4, "pt"), type = "closed")) +
  geom_text(data = piccole, aes(x = 9.8, y = y + hb + 0.15, label = fmt(pct)),
            hjust = 0, family = font_tesi, size = 3.2, colour = nero) +
  facet_wrap(~ grandezza) +
  scale_fill_manual(values = c("Sopra il piano" = pal_tesi[["corallo"]],
                               "Uguale al piano" = pal_tesi[["grigio"]],
                               "Sotto il piano" = pal_tesi[["blu"]]), name = NULL) +
  scale_y_continuous(breaks = 1:3, labels = c("Servizi", "Investimenti\nprivati\ncofinanziati",
                                              "Lavori pubblici"), expand = expansion(add = 0.1)) +
  scale_x_continuous(breaks = seq(0, 100, 25), labels = function(x) paste0(x, "%"),
                     expand = expansion(mult = c(0.01, 0.01))) +
  coord_cartesian(ylim = c(0.62, 3.55), clip = "off") +
  labs(x = "Quota di progetti", y = NULL) +
  guides(fill = guide_legend(keywidth = unit(16, "pt"), keyheight = unit(10, "pt"))) +
  tema_tesi(base_size = 10.5) +
  theme(panel.grid.major.y = element_blank(), panel.grid.major.x = element_blank(),
        axis.line.x = element_line(colour = nero, linewidth = 0.3),
        axis.ticks.x = element_line(colour = nero, linewidth = 0.3),
        axis.text.y = element_text(lineheight = 0.9),
        legend.position = "bottom", legend.text = element_text(size = 10, colour = nero),
        legend.margin = margin(2, 0, 0, 0),
        strip.text = element_text(family = font_tesi, size = 11, face = "bold", colour = nero),
        panel.spacing.x = unit(0.9, "cm"))

# in tesi: 13,61 x 6,45 cm (così sta in fondo a p. 67 senza spostare il par. 2.3)
salva_figura(g, "fig_2_13_esito_piano.png", altezza_cm = 6.396, larghezza_cm = 13.720)
