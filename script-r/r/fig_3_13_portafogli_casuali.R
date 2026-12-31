# =============================================================================
# Codifica del file: UTF-8
# Autore: Fabio Frasci
# fig_3_13_portafogli_casuali.R
# Figura 3.13 – L'errore sul totale di 10.000 portafogli di 100 lavori
# pubblici conclusi estratti a caso dal test.
# Dati: portafogli_100_lavori_conclusi.csv, prodotto dallo script
# conteggi_par_3_6.py (codice disponibile su richiesta): 10.000 portafogli di
# 100 lavori pubblici conclusi del test, estratti senza reinserimento con seed
# 20260918; per ciascuno l'errore sul totale, (stima - pagato) / pagato, in
# percentuale, del piano (stima naive), di ABE e della stima con il peso
# scelto sul totale (B = 77,3%). Percentili e quote coincidono con
# portafogli_casuali.csv.
# =============================================================================

source("00_tema_tesi.R")

e <- read.csv("portafogli_100_lavori_conclusi.csv", encoding = "UTF-8")
nomi <- c(naive = "Piano (stima naive)", abe = "ABE", peso_sul_totale = "Peso del portafoglio")
dati <- do.call(rbind, lapply(names(nomi), function(m)
  data.frame(metodo = nomi[[m]], errore = e[[m]])))
dati$metodo <- factor(dati$metodo, levels = unname(nomi))

quote <- do.call(rbind, lapply(names(nomi), function(m) data.frame(
  metodo = nomi[[m]],
  testo = paste0("entro ±5%: ", formatC(mean(abs(e[[m]]) <= 5) * 100, format = "f", digits = 1,
                                          decimal.mark = ","), "%\n",
                 "errore mediano: ", formatC(median(e[[m]]), format = "f", digits = 1,
                                             decimal.mark = ","), "%"))))
quote$testo <- gsub("-0,0%", "0,0%", quote$testo, fixed = TRUE)
quote$metodo <- factor(quote$metodo, levels = unname(nomi))

colori <- c("Piano (stima naive)" = "#7A828E", "ABE" = pal_tesi[["blu"]],
            "Peso del portafoglio" = pal_tesi[["verde"]])

g <- ggplot(dati, aes(x = errore, fill = metodo)) +
  annotate("rect", xmin = -5, xmax = 5, ymin = -Inf, ymax = Inf, fill = "#E6E8EC") +
  geom_histogram(binwidth = 1, boundary = 0, colour = NA) +
  geom_vline(xintercept = 0, colour = "#000000", linewidth = 0.4) +
  geom_text(data = quote, aes(x = 54, y = Inf, label = testo), inherit.aes = FALSE,
            hjust = 1, vjust = 1.3, size = 2.8, family = font_tesi, colour = "#000000",
            lineheight = 0.95) +
  scale_fill_manual(values = colori, guide = "none") +
  scale_x_continuous(breaks = seq(-10, 50, 10), labels = function(b) sub("-", "−", paste0(b, "%"))) +
  scale_y_continuous(labels = num_it, expand = expansion(mult = c(0, 0.08))) +
  facet_wrap(~ metodo, ncol = 1) +
  labs(x = "Errore sul totale, in percentuale del pagato (fascia grigia: entro ±5%)",
       y = "Portafogli") +
  tema_tesi(base_size = 10) +
  theme(strip.text = element_text(hjust = 0, face = "bold", colour = "#000000"), panel.grid.minor = element_blank())

salva_figura(g, "fig_3_13_portafogli_casuali.png", altezza_cm = 9.613, larghezza_cm = 14.197)
