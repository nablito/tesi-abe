# =============================================================================
# Codifica del file: UTF-8
# Autore: Fabio Frasci
# fig_3_12_portafoglio_euro.R
# Figura 3.12 – Il portafoglio dei progetti conclusi del test: finanziamento
# previsto, pagato e stime, in milioni di euro.
# Dati: peso_portafoglio.csv, prodotto dallo script conteggi_par_3_6.py
# (codice disponibile su richiesta), che usa le funzioni di Nablito ABE
# v1.0-tesi non modificate (divisione con seed 20260918, prior sul train,
# pesi ufficiali) e riproduce prima i valori di portafoglio.csv. Si usano le
# righe «solo conclusi»: per ogni classe il finanziamento previsto, il pagato,
# la stima di ABE e la stima con il peso scelto sull'errore del totale della
# validazione (B = 77,3% per i lavori pubblici, 58,7% per i servizi).
# Ogni stima è un segmento che parte dal pagato (linea verticale): la sua
# lunghezza è lo scarto dal pagato, scritto accanto in milioni.
# Pacchetti: ggplot2, scales
# =============================================================================

source("00_tema_tesi.R")
nero <- "#000000"

pp <- read.csv("peso_portafoglio.csv", encoding = "UTF-8")
names(pp)[1] <- "macro_classe"
pp <- pp[pp$insieme == "solo conclusi" & pp$metodo %in% c("naive", "abe", "peso_sul_totale"), ]
num <- function(x) label_number(accuracy = 1, big.mark = ".", decimal.mark = ",")(x)

righe <- data.frame(metodo = c("naive", "abe", "peso_sul_totale"),
                    nome = c("Finanziamento previsto", "Stima di ABE", "Stima con il peso\ndel portafoglio"),
                    y = c(3, 2, 1),
                    col = c("#8A939F", pal_tesi[["blu"]], pal_tesi[["verde"]]))
d <- merge(pp, righe, by = "metodo")
d$classe <- ifelse(d$macro_classe == "lavori_pubblici",
                   paste0("Lavori pubblici conclusi (", num(d$n_test), ")"),
                   paste0("Servizi conclusi (", num(d$n_test), ")"))
d$classe <- factor(d$classe, levels = unique(d$classe[order(d$macro_classe != "lavori_pubblici")]))
d$scarto <- d$stima_test_meur - d$pagato_test_meur
d$off <- ave(d$scarto, d$classe, FUN = max) * 0.09          # piccolo stacco tra punto ed etichetta
pag <- unique(d[, c("classe", "pagato_test_meur", "off")])

g <- ggplot(d, aes(y = y)) +
  geom_vline(data = pag, aes(xintercept = pagato_test_meur), colour = nero, linewidth = 0.6) +
  geom_segment(aes(x = pagato_test_meur, xend = stima_test_meur, yend = y, colour = col), linewidth = 1.3) +
  geom_point(aes(x = stima_test_meur, colour = col), size = 3.2) +
  geom_text(aes(x = stima_test_meur + off, y = y, label = paste0(num(stima_test_meur), " (+", num(scarto), ")")),
            hjust = 0, family = font_tesi, size = 3.2, colour = nero) +
  geom_point(data = pag, aes(x = pagato_test_meur, y = 0), shape = 18, size = 4.2, colour = nero) +
  geom_text(data = pag, aes(x = pagato_test_meur + off, y = 0, label = paste0(num(pagato_test_meur), " (riferimento)")),
            hjust = 0, family = font_tesi, size = 3.2, colour = nero) +
  facet_wrap(~ classe, scales = "free_x") +
  scale_colour_identity() +
  scale_y_continuous(breaks = c(3, 2, 1, 0),
                     labels = c("Finanziamento\nprevisto", "Stima di ABE", "Stima con il peso\ndel portafoglio", "Pagato"),
                     limits = c(-0.45, 3.5)) +
  scale_x_continuous(labels = num, expand = expansion(mult = c(0.06, 0.62))) +
  labs(x = "Milioni di euro", y = NULL) +
  tema_tesi(base_size = 10.5) +
  theme(panel.grid.major.y = element_blank(), panel.grid.minor = element_blank(),
        axis.text.y = element_text(lineheight = 0.9, colour = nero),
        strip.text = element_text(size = 10, face = "bold", colour = nero,
                                  margin = margin(t = 3, b = 5)),
        strip.clip = "off",
        panel.spacing.x = unit(0.9, "cm"))

salva_figura(g, "fig_3_12_portafoglio_euro.png", altezza_cm = 8.2, larghezza_cm = 14.045)
