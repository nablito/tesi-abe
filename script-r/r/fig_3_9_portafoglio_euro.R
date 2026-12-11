# =============================================================================
# Codifica del file: UTF-8
# fig_3_9_portafoglio_euro.R
# Figura 3.9 – Il portafoglio dei progetti conclusi del test: finanziamento
# previsto, pagato e stime, in milioni di euro.
# Dati: peso_portafoglio.csv, prodotto dallo script conteggi_par_3_6.py
# (cartella Claude\Conteggi_par_3.6), che usa le funzioni di Nablito ABE
# v1.0-tesi non modificate (divisione con seed 20260918, prior sul train,
# pesi ufficiali) e riproduce prima i valori di portafoglio.csv. Si usano le
# righe «solo conclusi»: per ogni classe il finanziamento previsto, il pagato,
# la stima di ABE e la stima con il peso scelto sull'errore del totale della
# validazione (B = 77,3% per i lavori pubblici, 58,7% per i servizi).
# =============================================================================

source("00_tema_tesi.R")

pp <- read.csv("peso_portafoglio.csv", encoding = "UTF-8")
names(pp)[1] <- "macro_classe"
pp <- pp[pp$insieme == "solo conclusi" & pp$macro_classe %in% c("lavori_pubblici", "servizi"), ]

voci <- c("Finanziamento previsto", "Pagato", "Stima di ABE", "Stima con il peso del portafoglio")
righe <- lapply(split(pp, pp$macro_classe), function(d) {
  v <- c(d$previsto_test_meur[d$metodo == "naive"], d$pagato_test_meur[1],
         d$stima_test_meur[d$metodo == "abe"], d$stima_test_meur[d$metodo == "peso_sul_totale"])
  data.frame(macro_classe = d$macro_classe[1], n = d$n_test[1], voce = voci, meur = v,
             scarto = v - d$pagato_test_meur[1])
})
dati <- do.call(rbind, righe)
dati$riquadro <- factor(ifelse(dati$macro_classe == "lavori_pubblici",
                               paste0("Lavori pubblici conclusi (", num_it(dati$n), ")"),
                               paste0("Servizi conclusi (", num_it(dati$n), ")")))
dati$voce <- factor(dati$voce, levels = voci)
dati$etichetta <- ifelse(dati$voce == "Pagato", num_it(round(dati$meur)),
                         paste0(num_it(round(dati$meur)), "\n(+", num_it(round(dati$scarto)), ")"))

colori <- c("Finanziamento previsto" = "#7A828E", "Pagato" = "#333333",
            "Stima di ABE" = pal_tesi[["blu"]], "Stima con il peso del portafoglio" = pal_tesi[["verde"]])

g <- ggplot(dati, aes(x = voce, y = meur, fill = voce)) +
  geom_col(width = 0.72) +
  geom_text(aes(label = etichetta), vjust = -0.25, lineheight = 0.9, size = 2.9,
            family = font_tesi, colour = "#333333") +
  scale_fill_manual(values = colori) +
  scale_y_continuous(labels = num_it, limits = c(0, 9900), breaks = seq(0, 8000, 2000),
                     expand = expansion(mult = c(0, 0.02))) +
  facet_wrap(~ riquadro, ncol = 2) +
  labs(x = NULL, y = "Milioni di euro") +
  tema_tesi(base_size = 10) +
  theme(axis.text.x = element_blank(), panel.grid.major.x = element_blank(),
        legend.margin = margin(0, 0, 0, 0), legend.box.spacing = unit(0.1, "cm"),
        panel.spacing.x = unit(0.6, "cm")) +
  guides(fill = guide_legend(nrow = 2))

salva_figura(g, "fig_3_9_portafoglio_euro.png", altezza_cm = 8.2)
