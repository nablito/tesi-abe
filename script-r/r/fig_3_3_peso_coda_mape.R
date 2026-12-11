# =============================================================================
# Codifica del file: UTF-8
# fig_3_3_peso_coda_mape.R
# Figura 3.3 – Il costo sul test: quota di progetti con costo effettivo quasi
# nullo e quota della somma degli errori che producono.
# Dati: peso_code_sul_mape.csv, prodotto dallo script conteggi_par_3_3.py
# (cartella Claude\Conteggi_par_3.3), che usa le funzioni di Nablito ABE
# v1.0-tesi senza modificarle e riproduce le metriche ufficiali del test.
# Si usano le righe della stima naive: per ogni classe e per il totale, la
# quota dei progetti del test con θ < −3 (costo effettivo sotto il 5% del
# previsto) e la quota della somma degli errori percentuali assoluti che
# quei progetti producono. A destra, il MAPE con e senza quei progetti.
# =============================================================================

source("00_tema_tesi.R")

pc <- read.csv("peso_code_sul_mape.csv", encoding = "UTF-8")
names(pc)[1] <- "macro_classe"
pc <- pc[pc$metodo == "naive", ]

nomi <- c(lavori_pubblici = "Lavori pubblici",
          investimenti_privati_cofinanziati = "Investimenti privati\ncofinanziati",
          servizi = "Servizi", TOTALE = "Totale")
pc$classe <- factor(nomi[pc$macro_classe], levels = rev(unname(nomi)))

misure <- c("Quota dei progetti", "Quota della somma degli errori")
dati <- rbind(
  data.frame(classe = pc$classe, misura = misure[1], valore = pc$quota_progetti_pct),
  data.frame(classe = pc$classe, misura = misure[2], valore = pc$quota_somma_ape_pct)
)
dati$misura <- factor(dati$misura, levels = rev(misure))
virgola <- function(x, d = 1) formatC(x, format = "f", digits = d, decimal.mark = ",", big.mark = ".")
dati$etichetta <- ifelse(dati$misura == misure[1], paste0(virgola(dati$valore, 2), "%"),
                         paste0(virgola(dati$valore), "%"))

mape <- data.frame(classe = pc$classe,
                   testo = paste0(virgola(pc$mape), "% → ", virgola(pc$mape_senza), "%"))

g <- ggplot(dati, aes(x = valore, y = classe, fill = misura)) +
  geom_col(position = position_dodge(width = 0.78), width = 0.72) +
  geom_text(aes(label = etichetta), position = position_dodge(width = 0.78),
            hjust = -0.12, family = font_tesi, size = 2.7, colour = "#333333") +
  geom_text(data = mape, aes(x = 118, y = classe, label = testo), inherit.aes = FALSE,
            hjust = 0, family = font_tesi, size = 2.7, colour = "#333333") +
  annotate("text", x = 118, y = 4.62, label = "MAPE con → senza", hjust = 0,
           family = font_tesi, size = 2.7, colour = "#555555", fontface = "italic") +
  scale_fill_manual(values = c("Quota dei progetti" = "#7A828E",
                               "Quota della somma degli errori" = pal_tesi[["blu"]]),
                    breaks = misure) +
  scale_x_continuous(breaks = seq(0, 100, 25), labels = function(b) paste0(b, "%"),
                     limits = c(0, 152), expand = c(0, 0)) +
  coord_cartesian(clip = "off") +
  labs(x = "Progetti con θ < −3 sul test (stima naive)",
       y = NULL) +
  tema_tesi(base_size = 10) +
  theme(panel.grid.major.y = element_blank(),
        legend.margin = margin(0, 0, 0, 0), legend.box.spacing = unit(0.15, "cm"),
        plot.margin = margin(14, 8, 6, 6))

salva_figura(g, "fig_3_3_peso_coda_mape.png", altezza_cm = 7.6)
