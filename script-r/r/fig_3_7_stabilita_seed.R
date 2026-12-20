# =============================================================================
# Codifica del file: UTF-8
# Autore: Fabio Frasci
# fig_3_7_stabilita_seed.R
# Figura 3.7 – Il costo dei lavori pubblici al variare del seed: MdAPE e
# PRED(25) dei quattro metodi.
# Dati: seed_metodi.csv, prodotto dallo script conteggi_par_3_4.py (cartella
# Conteggi_par_3.4), che ripete l'intera procedura di Nablito ABE
# v1.0-tesi (funzioni non modificate) con i seed 20260918, 1, 2 e 3 e
# riproduce i valori ufficiali di stabilita_seed_lavori_pubblici_costo.csv.
# Si usano le righe del costo dei lavori pubblici sul test di ciascun seed.
# =============================================================================

source("00_tema_tesi.R")

sm <- read.csv("seed_metodi.csv", encoding = "UTF-8")
names(sm)[1] <- "seed"
sm <- sm[sm$metrica == "costo", ]

nomi <- c(naive = "Stima naive", baseline = "Baseline di classe", abe_grezzo = "ABE",
          abe_robusto = "ABE, prior robusta")
colori <- c("Stima naive" = "#7A828E", "Baseline di classe" = pal_tesi[["ambra"]],
            "ABE" = pal_tesi[["blu"]], "ABE, prior robusta" = pal_tesi[["verde"]])
forme <- c("Stima naive" = 16, "Baseline di classe" = 15, "ABE" = 17, "ABE, prior robusta" = 18)
sm$metodo <- factor(nomi[sm$metodo], levels = unname(nomi))
sm$seed_lab <- factor(ifelse(sm$seed == 20260918, "20260918\n(riferimento)", as.character(sm$seed)),
                      levels = rev(c("20260918\n(riferimento)", "1", "2", "3")))

pannelli <- c("MdAPE (più basso è meglio)", "PRED(25) (più alto è meglio)")
dati <- rbind(
  data.frame(pannello = pannelli[1], seed = sm$seed_lab, metodo = sm$metodo, valore = sm$mdape),
  data.frame(pannello = pannelli[2], seed = sm$seed_lab, metodo = sm$metodo, valore = sm$pred25)
)
dati$pannello <- factor(dati$pannello, levels = pannelli)

g <- ggplot(dati, aes(x = valore, y = seed, colour = metodo, shape = metodo)) +
  geom_point(size = 2.3) +
  scale_colour_manual(values = colori) +
  scale_shape_manual(values = forme) +
  scale_x_continuous(labels = function(b) paste0(formatC(b, format = "f", digits = 1, decimal.mark = ","), "%")) +
  facet_wrap(~ pannello, ncol = 2, scales = "free_x") +
  labs(x = "Costo dei lavori pubblici, test di ciascun seed", y = "Seed") +
  tema_tesi(base_size = 10) +
  theme(panel.spacing.x = unit(0.6, "cm"), legend.margin = margin(0, 0, 0, 0),
        legend.box.spacing = unit(0.15, "cm")) +
  guides(colour = guide_legend(nrow = 1), shape = guide_legend(nrow = 1))

# Testo ingrandito come in tesi: eseguire con Sys.setenv(FIG_K = "1.1")
salva_figura(g, "fig_3_7_stabilita_seed.png", altezza_cm = 6.6, larghezza_cm = 14.173, taglia_sopra_px = 86)
