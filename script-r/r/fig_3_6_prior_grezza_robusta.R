# =============================================================================
# Codifica del file: UTF-8
# Autore: Fabio Frasci
# fig_3_6_prior_grezza_robusta.R
# Figura 3.6 – La media di θ della prior, grezza e senza i progetti con
# θ < −3, per classe e grandezza.
# Dati: prior_grezza_robusta.csv, prodotto dallo script conteggi_par_3_3.py
# (cartella Conteggi_par_3.3) con la funzione fit di Nablito ABE
# v1.0-tesi, sul train: media grezza e media senza i progetti con θ < −3
# (opzione min_theta = −3 di ABE). Il punto è la media grezza, la punta
# della freccia la media senza la coda; la linea verticale segna lo zero.
# =============================================================================

source("00_tema_tesi.R")

pr <- read.csv("prior_grezza_robusta.csv", encoding = "UTF-8")
names(pr)[1] <- "macro_classe"

nomi <- c(lavori_pubblici = "Lavori pubblici",
          investimenti_privati_cofinanziati = "Investimenti privati\ncofinanziati",
          servizi = "Servizi")
colori <- c("Lavori pubblici" = pal_tesi[["corallo"]],
            "Investimenti privati\ncofinanziati" = pal_tesi[["blu"]],
            "Servizi" = pal_tesi[["verde"]])
pr$classe <- factor(nomi[pr$macro_classe], levels = rev(unname(nomi)))
pr$grandezza <- factor(ifelse(pr$metrica == "costo", "Costo", "Durata"), levels = c("Costo", "Durata"))

segno <- function(x) {
  s <- formatC(abs(x), format = "f", digits = 3, decimal.mark = ",")
  ifelse(x < 0, paste0("−", s), paste0("+", s))
}
pr$testo <- paste0(segno(pr$mu_grezza), " → ", segno(pr$mu_robusta))
pr$x_testo <- (pr$mu_grezza + pr$mu_robusta) / 2

g <- ggplot(pr, aes(y = classe, colour = classe)) +
  geom_vline(xintercept = 0, colour = "#8A8F98", linewidth = 0.4) +
  geom_segment(aes(x = mu_grezza, xend = mu_robusta, yend = classe), linewidth = 0.7,
               arrow = arrow(length = unit(0.13, "cm"), type = "closed")) +
  geom_point(aes(x = mu_grezza), size = 2.2) +
  geom_label(aes(x = x_testo, y = as.numeric(classe) + 0.3, label = testo), family = font_tesi,
             size = 2.5, colour = "#000000", fill = "white", label.size = 0,
             label.padding = unit(0.06, "cm")) +
  scale_colour_manual(values = colori, guide = "none") +
  scale_x_continuous(limits = c(-0.26, 0.11), breaks = c(-0.2, -0.1, 0, 0.1),
                     labels = function(b) sub("^-", "−", formatC(b, format = "f", digits = 1, decimal.mark = ","))) +
  facet_wrap(~ grandezza, ncol = 2) +
  labs(x = "Media di θ sul train\n(punto: prior grezza; freccia: senza i progetti con θ < −3)", y = NULL) +
  tema_tesi(base_size = 10) +
  theme(panel.grid.major.y = element_blank(), panel.spacing.x = unit(0.5, "cm"))

# Testo ingrandito come in tesi: eseguire con Sys.setenv(FIG_K = "1.1")
salva_figura(g, "fig_3_6_prior_grezza_robusta.png", altezza_cm = 6.0, larghezza_cm = 14.384, taglia_sopra_px = 88)
