# =============================================================================
# Codifica del file: UTF-8
# fig_2_15_costo_previsto_classi.R
# Figura 2.15 – Il costo previsto nelle tre classi (scala logaritmica).
# Dati: Nablito ABE v1.0-tesi, data/processed/costo_previsto_per_classe.csv
# (dataset di lavoro intero, 1.359.176 progetti: classe e costo previsto,
# quota pubblica + quota privata, in euro). L'asse va da 1 € a 100 milioni di
# euro: restano fuori dal riquadro 66 progetti (4 sotto 1 €, 62 sopra 100
# milioni), che entrano comunque nel calcolo dei violini e delle scatole.
# =============================================================================

source("00_tema_tesi.R")

costo <- read.csv("costo_previsto_per_classe.csv", encoding = "UTF-8")
names(costo)[1] <- "macro_classe"   # toglie l'eventuale BOM dal nome
nomi <- c(lavori_pubblici = "Lavori pubblici",
          investimenti_privati_cofinanziati = "Investimenti privati\ncofinanziati",
          servizi = "Servizi")
costo$classe <- factor(nomi[costo$macro_classe], levels = rev(nomi))
costo <- costo[costo$costo_previsto > 0, ]

euro <- function(x) paste(format(x, big.mark = ".", decimal.mark = ",",
                                 scientific = FALSE, trim = TRUE), "€")
mediane <- aggregate(costo_previsto ~ classe, data = costo, FUN = median)
mediane$etichetta <- paste0("mediana ", euro(round(mediane$costo_previsto)))

colori <- c("Lavori pubblici" = pal_tesi[["corallo"]],
            "Investimenti privati\ncofinanziati" = pal_tesi[["blu"]],
            "Servizi" = pal_tesi[["verde"]])

g <- ggplot(costo, aes(x = costo_previsto, y = classe, fill = classe)) +
  geom_violin(colour = NA, alpha = 0.35, scale = "width", width = 0.85) +
  geom_boxplot(width = 0.16, outlier.shape = NA, colour = "#333333",
               linewidth = 0.35, alpha = 0.9) +
  geom_label(data = mediane,
             aes(x = costo_previsto, y = classe, label = etichetta),
             nudge_y = 0.38, family = font_tesi, size = 2.9, colour = "#333333",
             fill = "white", label.size = 0, label.padding = unit(0.08, "lines"),
             inherit.aes = FALSE) +
  scale_x_log10(breaks = 10^(0:8),
                labels = c("1 €", "10 €", "100 €", "1.000 €", "10.000 €",
                           "100.000 €", "1 mln €", "10 mln €", "100 mln €")) +
  coord_cartesian(xlim = c(1, 1e8)) +
  scale_fill_manual(values = colori, guide = "none") +
  labs(x = "Costo previsto (scala logaritmica)", y = NULL) +
  tema_tesi(base_size = 10) +
  theme(panel.grid.major.y = element_blank())

salva_figura(g, "fig_2_15_costo_previsto_classi.png", altezza_cm = 7.0)
