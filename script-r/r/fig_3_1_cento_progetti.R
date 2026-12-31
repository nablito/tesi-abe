# =============================================================================
# Codifica del file: UTF-8
# Autore: Fabio Frasci
# fig_3_1_cento_progetti.R
# Figura 3.1 – Perché la baseline di classe coincide quasi sempre con la stima
# naive: cento progetti per classe e grandezza, in ordine di esito rispetto
# al piano.
# Dati: audit_previsto_effettivo.csv (lo stesso file della Figura 2.13,
# dataset di lavoro intero; la durata sui progetti con durata pianificata > 0).
# Ogni pallino vale l'1% dei progetti (quote arrotondate all'intero con il
# metodo dei resti più grandi, così la somma è sempre 100: le quote sopra il
# piano del costo di lavori pubblici e investimenti, 0,3% e 0,1%, non arrivano
# a un pallino). I pallini sono in ordine: prima i progetti sotto il piano,
# poi quelli uguali, poi quelli sopra, riga per riga dall'alto. Il cinquantesimo
# pallino, cerchiato, è il progetto di mezzo: la mediana. La linea tratteggiata
# divide le due metà. Sotto ogni griglia, lo scostamento mediano che la
# baseline applica al piano (par. 3.1, calcolato su train e validazione).
# =============================================================================

source("00_tema_tesi.R")

audit <- read.csv("audit_previsto_effettivo.csv", encoding = "UTF-8")
audit <- audit[audit$macro_classe != "TOTALE", ]

classi <- c(lavori_pubblici = "Lavori pubblici",
            investimenti_privati_cofinanziati = "Investimenti privati\ncofinanziati",
            servizi = "Servizi")
esiti <- c("Sotto il piano", "Uguale al piano", "Sopra il piano")
# scostamento mediano applicato dalla baseline (par. 3.1)
mediana <- c("lavori_pubblici.Costo" = "−2,92%")

cento <- function(p) {                       # quote in pallini interi che sommano a 100
  base <- floor(p); resto <- p - base
  agg <- 100 - sum(base)
  if (agg > 0) base[order(-resto)[seq_len(agg)]] <- base[order(-resto)[seq_len(agg)]] + 1
  base
}

righe <- list()
for (i in seq_len(nrow(audit))) {
  a <- audit[i, ]
  quote <- list(Costo  = c(a$pct_costo_eff_minore_previsto, a$pct_costo_eff_uguale_previsto,
                           a$pct_costo_eff_maggiore_previsto),
                Durata = c(a$pct_durata_eff_minore_pianificata, a$pct_durata_eff_uguale_pianificata,
                           a$pct_durata_eff_maggiore_pianificata))
  for (gr in names(quote)) {
    n <- cento(quote[[gr]])
    k <- 0:99
    righe[[length(righe) + 1]] <- data.frame(
      classe = classi[[a$macro_classe]], grandezza = gr,
      esito = rep(esiti, times = n), x = k %% 10, y = 9 - k %/% 10, ordine = k + 1,
      med = ifelse(is.na(mediana[paste(a$macro_classe, gr, sep = ".")]), "0%",
                   mediana[paste(a$macro_classe, gr, sep = ".")]))
  }
}
d <- do.call(rbind, righe)
d$classe <- factor(d$classe, levels = unname(classi))
d$grandezza <- factor(d$grandezza, levels = c("Costo", "Durata"))
d$esito <- factor(d$esito, levels = esiti)
centro <- d[d$ordine == 50, ]
etich <- unique(d[, c("classe", "grandezza", "med")])
etich$lab <- paste0("scostamento mediano ", etich$med)

g <- ggplot(d, aes(x = x, y = y)) +
  geom_segment(data = transform(etich, x0 = -0.6, x1 = 9.6, y0 = 4.5),            # una linea per griglia
               aes(x = x0, xend = x1, y = y0, yend = y0), linetype = "22", colour = "#333333", linewidth = 0.4, inherit.aes = FALSE) +
  geom_point(aes(colour = esito), size = 1.9) +
  geom_point(data = centro, shape = 21, size = 3.6, stroke = 0.8, colour = "#111111", fill = NA) +
  geom_text(data = etich, aes(x = 4.5, y = -1.35, label = lab), family = font_tesi, size = 2.75,
            colour = "#000000", inherit.aes = FALSE) +
  facet_grid(grandezza ~ classe, switch = "y") +
  scale_colour_manual(values = c("Sotto il piano" = pal_tesi[["blu"]], "Uguale al piano" = pal_tesi[["grigio"]],
                                 "Sopra il piano" = pal_tesi[["corallo"]]), name = NULL) +
  scale_x_continuous(limits = c(-0.7, 9.7), expand = c(0, 0)) +
  scale_y_continuous(limits = c(-1.9, 9.6), expand = c(0, 0)) +
  coord_cartesian(clip = "off") +
  guides(colour = guide_legend(override.aes = list(size = 3))) +
  labs(x = NULL, y = NULL,
       caption = "Ogni pallino è l’1% dei progetti. È cerchiato il cinquantesimo, cioè la mediana.") +
  tema_tesi(base_size = 10) +
  theme(axis.text = element_blank(), axis.ticks = element_blank(), axis.line = element_blank(),
        panel.grid.major = element_blank(), panel.grid.minor = element_blank(), panel.spacing.x = unit(0.5, "cm"), panel.spacing.y = unit(0.3, "cm"),
        strip.text = element_text(colour = "#000000"), strip.placement = "outside",
        plot.caption = element_text(hjust = 0.5, colour = "#000000", size = rel(0.9)),
        legend.margin = margin(0, 0, 0, 0), legend.box.spacing = unit(0.15, "cm"))

# Testo ingrandito come in tesi: eseguire con Sys.setenv(FIG_K = "1.1")
salva_figura(g, "fig_3_1_cento_progetti.png", altezza_cm = 10.5, larghezza_cm = 14.4083)
