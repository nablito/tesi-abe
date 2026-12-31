# =============================================================================
# Codifica del file: UTF-8
# Autore: Fabio Frasci
# fig_1_16_bayes.R
# Figura 1.16 – Aggiornamento bayesiano nel modello normale: distribuzione a priori,
# verosimiglianza e distribuzione a posteriori (dati illustrativi).
# Modello: Gelman et al. (2013), p. 40. Con prior N(mu0, tau0^2) e dato y con
# varianza sigma^2, la media a posteriori è mu1 = (1 - B) * y + B * mu0, con
# B = sigma^2 / (sigma^2 + tau0^2), e la varianza a posteriori è
# 1 / (1 / tau0^2 + 1 / sigma^2).
# Valori illustrativi: l'informazione incerta su un singolo progetto viene
# avvicinata alla media della sua classe di riferimento, come in ABE.
# =============================================================================

source("00_tema_tesi.R")

mu0 <- 0.10; tau0 <- 0.08      # prior: media della classe di riferimento e sua incertezza
y   <- 0.30; sigma <- 0.10     # dato: scostamento indicato per il singolo progetto
B   <- sigma^2 / (sigma^2 + tau0^2)
mu1 <- (1 - B) * y + B * mu0
sd1 <- sqrt(1 / (1 / tau0^2 + 1 / sigma^2))

x <- seq(-0.2, 0.6, length.out = 600)
curve <- rbind(
  data.frame(x = x, d = dnorm(x, mu0, tau0),  serie = "Prior (classe)"),
  data.frame(x = x, d = dnorm(x, y, sigma),   serie = "Verosimiglianza (progetto)"),
  data.frame(x = x, d = dnorm(x, mu1, sd1),   serie = "Posterior")
)
curve$serie <- factor(curve$serie, levels = unique(curve$serie))
colori <- setNames(c(pal_tesi[["blu"]], pal_tesi[["ambra"]], pal_tesi[["corallo"]]),
                   levels(curve$serie))

num2 <- label_number(accuracy = 0.01, decimal.mark = ",")
medie <- data.frame(x = c(mu0, y, mu1), serie = levels(curve$serie),
                    etichetta = c(paste0("μ₀ = ", num2(mu0)), paste0("y = ", num2(y)),
                                  paste0("μ₁ = ", num2(mu1))))
medie$serie <- factor(medie$serie, levels = levels(curve$serie))
# per le scritte l'ambra è troppo chiaro sul bianco: si usa una tonalità più scura
medie$col_txt <- c(pal_tesi[["blu"]], "#A87A1E", pal_tesi[["corallo"]])
medie$hj <- c(1.05, -0.4, -0.05)   # etichette sfalsate per non sovrapporsi
altezza <- max(curve$d)

g <- ggplot(curve, aes(x, d, colour = serie, fill = serie)) +
  geom_area(data = subset(curve, serie == "Posterior"),
            alpha = 0.18, colour = NA, show.legend = FALSE) +
  geom_line(linewidth = 1.1) +
  geom_segment(data = medie, aes(x = x, xend = x, y = 0, yend = altezza * 1.04),
               linetype = "dashed", linewidth = 0.5, show.legend = FALSE) +
  geom_text(data = medie, aes(x = x, y = altezza * 1.1, label = etichetta, hjust = hj),
            colour = medie$col_txt,
            family = font_tesi, size = 3.4, show.legend = FALSE) +
  annotate("text", x = 0.47, y = altezza * 0.62, hjust = 0, family = font_tesi,
           size = 3.4, colour = "#000000",
           label = paste0("B = ", num2(B), "\nla stima si sposta\ndel ", round(B * 100),
                          "% verso μ₀")) +
  scale_colour_manual(values = colori) +
  scale_fill_manual(values = colori, guide = "none") +
  scale_x_continuous(labels = function(v) sub("-", "−", num2(v)), breaks = seq(-0.2, 0.6, 0.2)) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.12))) +
  labs(x = "Scostamento (logaritmo del rapporto tra valore effettivo e pianificato)",
       y = "Densità di probabilità") +
  tema_tesi() +
  theme(legend.position = "bottom", axis.text.y = element_blank(),
        legend.margin = margin(0, 0, 0, 0),
        panel.grid.major.y = element_blank())

salva_figura(g, "fig_1_16_bayes.png", altezza_cm = 6, larghezza_cm = 14.305)
