# =============================================================================
# Codifica del file: UTF-8
# Autore: Fabio Frasci
# fig_1_18_credibilita.R
# Figura 1.18 – Errori di previsione della credibilità attuariale, dell'OLS e del
# LASSO per categoria di opera (MAPE e WAPE, in %).
# Dati: Rokicki e Ostaszewski (2022), Table 3, p. 8 (banca dati 1) e
# Table 4, p. 9 (banca dati 2).
# =============================================================================

source("00_tema_tesi.R")

cat_lev <- c("Strade (1)", "Ferrovie (1)", "Strade (2)", "Ferrovie (2)",
             "Ambiente (2)", "Servizi pubblici (2)")
err <- data.frame(
  categoria = rep(cat_lev, each = 3),
  metodo    = rep(c("Credibilità attuariale", "OLS", "LASSO"), times = 6),
  MAPE = c( 7.10, 10.15,  8.37,   33.09, 31.38, 33.45,
            8.04,  9.02,  9.02,   26.02, 23.78, 23.57,
           30.17, 29.65, 29.50,   13.21, 13.68, 13.68),
  WAPE = c( 4.35,  7.32,  4.79,   25.79, 32.38, 33.56,
            4.45,  4.81,  4.79,   23.45, 26.68, 26.39,
           21.83, 22.63, 22.56,   10.82, 12.92, 12.92)
)
lungo <- rbind(
  data.frame(err[, 1:2], metrica = "MAPE", valore = err$MAPE),
  data.frame(err[, 1:2], metrica = "WAPE", valore = err$WAPE)
)
lungo$categoria <- factor(lungo$categoria, levels = rev(cat_lev))
lungo$metodo <- factor(lungo$metodo, levels = c("Credibilità attuariale", "OLS", "LASSO"))
colori <- c("Credibilità attuariale" = pal_tesi[["corallo"]],
            "OLS" = pal_tesi[["blu"]], "LASSO" = pal_tesi[["verde"]])
forme <- c("Credibilità attuariale" = 16, "OLS" = 17, "LASSO" = 15)

g <- ggplot(lungo, aes(valore, categoria, colour = metodo, shape = metodo)) +
  geom_line(aes(group = categoria), colour = pal_tesi[["grigio"]], linewidth = 0.8) +
  geom_point(size = 2.8, alpha = 0.9) +
  facet_wrap(~ metrica, nrow = 1) +
  scale_colour_manual(values = colori) +
  scale_shape_manual(values = forme) +
  scale_x_continuous(labels = function(x) paste0(x, "%"), limits = c(0, 36)) +
  labs(x = "Errore di previsione", y = NULL) +
  tema_tesi() +
  theme(strip.text = element_text(face = "bold", size = 11),
        panel.grid.major.y = element_line(colour = "#F0F1F3"),
        panel.spacing = unit(0.8, "cm"))

salva_figura(g, "fig_1_18_credibilita.png", altezza_cm = 6.8, larghezza_cm = 12.550)
