# =============================================================================
# Codifica del file: UTF-8
# Autore: Fabio Frasci
# fig_1_15_errore_flessibilita.R
# Figura 1.15 – Errore sui dati di addestramento e su dati nuovi al crescere della
# flessibilità del modello (dati simulati).
# Esempio costruito sul modello di James et al. (2021), Figure 2.9, p. 31:
# funzione vera non lineare f(x), rumore normale con varianza 1, campioni di
# addestramento di 50 osservazioni, stima con smoothing spline a gradi di
# libertà crescenti. Errore quadratico medio (MSE) sul campione di
# addestramento e su 10.000 osservazioni nuove, in media su 200 campioni.
# La linea tratteggiata è l'errore irriducibile, Var(e) = 1.
# =============================================================================

source("00_tema_tesi.R")
set.seed(2026)

f_vera <- function(x) 2 + 3 * sin(x / 12) + 0.03 * x
n <- 50; n_nuovi <- 10000; repliche <- 200
gradi <- c(2, 3, 4, 5, 6, 8, 10, 12, 15, 18, 22, 26, 30)

x_nuovi <- runif(n_nuovi, 0, 100)
y_nuovi <- f_vera(x_nuovi) + rnorm(n_nuovi)
mse <- matrix(NA, repliche, length(gradi) * 2)
for (r in seq_len(repliche)) {
  x <- runif(n, 0, 100); y <- f_vera(x) + rnorm(n)
  for (k in seq_along(gradi)) {
    fit <- smooth.spline(x, y, df = gradi[k])
    mse[r, k] <- mean((y - predict(fit, x)$y)^2)
    mse[r, length(gradi) + k] <- mean((y_nuovi - predict(fit, x_nuovi)$y)^2)
  }
}
err <- data.frame(
  gradi = rep(gradi, 2),
  mse   = colMeans(mse),
  tipo  = rep(c("Dati di addestramento", "Dati nuovi"), each = length(gradi))
)
minimo <- err[err$tipo == "Dati nuovi", ][which.min(err$mse[err$tipo == "Dati nuovi"]), ]

g <- ggplot(err, aes(gradi, mse, colour = tipo)) +
  geom_hline(yintercept = 1, linetype = "dashed", colour = "#666666", linewidth = 0.5) +
  annotate("text", x = 30, y = 0.93, label = "errore irriducibile", hjust = 1,
           vjust = 1, family = font_tesi, size = 2.7, colour = "#000000") +
  geom_line(linewidth = 0.9) +
  geom_point(size = 1.6) +
  annotate("point", x = minimo$gradi, y = minimo$mse, shape = 21, size = 3.6,
           colour = pal_tesi[["corallo"]], stroke = 0.9) +
  annotate("text", x = minimo$gradi + 0.6, y = minimo$mse + 0.42, hjust = 0, vjust = 0,
           label = "errore minimo sui dati nuovi", family = font_tesi, size = 2.7, colour = "#000000") +
  scale_colour_manual(values = c(pal_tesi[["blu"]], pal_tesi[["corallo"]])) +
  scale_x_continuous(breaks = c(2, 5, 10, 15, 20, 25, 30)) +
  scale_y_continuous(labels = num_it, breaks = 0:3) +
  coord_cartesian(ylim = c(0, 3.1)) +
  labs(x = "Flessibilità del modello (gradi di libertà)",
       y = NULL, subtitle = "Errore quadratico medio") +
  tema_tesi(base_size = 9.5) +
  theme(legend.margin = margin(0, 0, 0, 0), legend.box.spacing = unit(2, "pt"),
        plot.subtitle = element_text(size = 8.5, colour = "#000000", margin = margin(0, 0, 2, 0)),
        plot.margin = margin(2, 8, 2, 2))

salva_figura(g, "fig_1_15_errore_flessibilita.png", altezza_cm = 4.6, larghezza_cm = 10.611)
print(err)
