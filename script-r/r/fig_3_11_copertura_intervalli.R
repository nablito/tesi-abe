# =============================================================================
# Codifica del file: UTF-8
# Autore: Fabio Frasci
# fig_3_11_copertura_intervalli.R
# Figura 3.11 – La copertura degli intervalli al 95% sul test, per classe e
# grandezza: intervallo del modello e intervallo conformale.
# Dati: copertura_intervalli.csv di Nablito ABE v1.0-tesi (data/processed),
# copiato senza modifiche. Per ciascuna delle sei combinazioni di classe e
# grandezza: quota dei progetti del test il cui valore effettivo cade
# nell'intervallo al 95% del modello e nell'intervallo conformale.
# =============================================================================

source("00_tema_tesi.R")

ci <- read.csv("copertura_intervalli.csv", encoding = "UTF-8")
names(ci)[1] <- "macro_classe"

classi <- c(lavori_pubblici = "Lavori pubblici",
            investimenti_privati_cofinanziati = "Investimenti privati",
            servizi = "Servizi")
ci$riga <- paste0(classi[ci$macro_classe], ", ", ci$metrica,
                  " (n = ", num_it(ci$n_test), ")")
ordine <- unique(ci$riga[order(match(ci$macro_classe, names(classi)), ci$metrica)])
ci$riga <- factor(ci$riga, levels = rev(ordine))
ci$tipo <- factor(ifelse(ci$tipo_intervallo == "modello", "Intervallo del modello",
                         "Intervallo conformale (prototipo)"),
                  levels = c("Intervallo del modello", "Intervallo conformale (prototipo)"))

estremi <- do.call(rbind, lapply(split(ci, ci$riga), function(d)
  data.frame(riga = d$riga[1], da = min(d$copertura_pct), a = max(d$copertura_pct))))

g <- ggplot(ci, aes(x = copertura_pct, y = riga)) +
  geom_vline(xintercept = 95, linetype = "dashed", colour = "#333333", linewidth = 0.4) +
  annotate("text", x = 95, y = 6.55, label = "copertura dichiarata: 95%",
           family = font_tesi, size = 3, hjust = 1.04, colour = "#000000") +
  geom_segment(data = estremi, aes(x = da, xend = a, y = riga, yend = riga),
               inherit.aes = FALSE, colour = pal_tesi[["grigio"]], linewidth = 0.8) +
  geom_point(aes(colour = tipo, shape = tipo), size = 2.4, stroke = 0.9) +
  scale_colour_manual(values = c("Intervallo del modello" = "#7A828E",
                                 "Intervallo conformale (prototipo)" = pal_tesi[["blu"]])) +
  scale_shape_manual(values = c("Intervallo del modello" = 1,
                                "Intervallo conformale (prototipo)" = 16)) +
  scale_x_continuous(limits = c(48, 100), breaks = seq(50, 100, 10),
                     labels = function(b) paste0(b, "%")) +
  scale_y_discrete(expand = expansion(add = c(0.6, 1))) +
  labs(x = "Progetti del test con il valore effettivo\ndentro l’intervallo", y = NULL) +
  guides(colour = guide_legend(nrow = 2), shape = guide_legend(nrow = 2)) +
  tema_tesi(base_size = 10) +
  theme(panel.grid.major.y = element_blank(), legend.margin = margin(0, 0, 0, 0),
        legend.box.spacing = unit(0.15, "cm"),
        legend.key.height = unit(12, "pt"), plot.margin = margin(8, 12, 4, 8))

# Testo ingrandito come in tesi: eseguire con Sys.setenv(FIG_K = "1.1")
salva_figura(g, "fig_3_11_copertura_intervalli.png", altezza_cm = 7.2, larghezza_cm = 13.700)
