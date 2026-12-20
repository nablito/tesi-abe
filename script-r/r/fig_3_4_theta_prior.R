# =============================================================================
# Codifica del file: UTF-8
# Autore: Fabio Frasci
# fig_3_4_theta_prior.R
# Figura 3.4 – La distribuzione di θ del costo nelle tre classi e la prior
# normale.
# In alto, per ogni classe, la quota di progetti con θ esattamente pari a zero
# (costo effettivo uguale al previsto). In basso, gli altri progetti in
# intervalli di θ ampi 0,1, come quota di tutti i progetti della classe, con
# la curva della prior normale di ABE (media e varianza di θ sul train) nella
# stessa unità (quota per intervallo di 0,1).
# Dati: Nablito ABE v1.0-tesi, data/processed/theta_distribuzioni.csv
# (θ = ln(effettivo/previsto) per ogni progetto del dataset di lavoro,
# 1.359.176 righe per il costo) e data/processed/abe_grezzo_parametri.csv
# (prior di ABE, Tabella 2.4). L'asse orizzontale va da −2 a +1: i progetti
# fuori dal riquadro entrano comunque nel calcolo delle quote.
# Pacchetti: ggplot2, scales, patchwork, readr
# =============================================================================

source("00_tema_tesi.R")
library(patchwork)
nero <- "#000000"

theta <- readr::read_csv("theta_distribuzioni.csv", show_col_types = FALSE)
names(theta)[1] <- "macro_classe"
theta <- theta[theta$metrica == "costo", ]
prior <- read.csv("abe_grezzo_parametri.csv", encoding = "UTF-8")
names(prior)[1] <- "macro_classe"
prior <- prior[prior$metrica == "costo", ]

cl <- data.frame(macro_classe = c("lavori_pubblici", "investimenti_privati_cofinanziati", "servizi"),
                 nome = c("Lavori pubblici", "Investimenti privati\ncofinanziati", "Servizi"),
                 col = c(pal_tesi[["corallo"]], pal_tesi[["blu"]], pal_tesi[["verde"]]))
cl$nome <- factor(cl$nome, levels = cl$nome)
pct <- function(x) paste0(label_number(accuracy = 0.1, decimal.mark = ",")(x), "%")

# quota con θ = 0 e istogramma degli altri progetti
zero <- do.call(rbind, lapply(seq_len(nrow(cl)), function(i) {
  v <- theta$theta[theta$macro_classe == cl$macro_classe[i]]
  data.frame(nome = cl$nome[i], q = 100 * mean(v == 0), col = cl$col[i])
}))
isto <- do.call(rbind, lapply(seq_len(nrow(cl)), function(i) {
  v <- theta$theta[theta$macro_classe == cl$macro_classe[i]]
  n <- length(v); v <- v[v != 0]
  k <- round(v / 0.1)                                   # intervalli centrati sui multipli di 0,1
  tb <- table(k[k >= -20 & k <= 10])
  data.frame(nome = cl$nome[i], x = as.numeric(names(tb)) / 10, q = 100 * as.numeric(tb) / n,
             col = cl$col[i])
}))
curva <- do.call(rbind, lapply(seq_len(nrow(cl)), function(i) {
  p <- prior[prior$macro_classe == cl$macro_classe[i], ]
  x <- seq(-2, 1, by = 0.01)
  data.frame(nome = cl$nome[i], x = x, y = 100 * 0.1 * dnorm(x, p$mu, sqrt(p$sigma_classe2)))
}))
for (d in c("zero", "isto", "curva")) assign(d, transform(get(d), nome = factor(nome, levels = levels(cl$nome))))

tema_pannelli <- tema_tesi(base_size = 10) +
  theme(strip.text = element_text(size = 9.5, face = "bold", colour = nero, lineheight = 0.9),
        panel.grid.minor = element_blank(), panel.spacing.x = unit(0.5, "cm"),
        axis.title.y = element_text(size = 9, colour = nero))
asse_x <- scale_x_continuous(limits = c(-2.05, 1.05), breaks = -2:1, labels = c("−2", "−1", "0", "+1"))

# in alto: progetti con θ = 0
ga <- ggplot(zero) +
  geom_segment(aes(x = 0, xend = 0, y = 0, yend = q, colour = col), linewidth = 1.2) +
  geom_point(aes(x = 0, y = q, colour = col), size = 2.6) +
  geom_text(aes(x = 0.12, y = q, label = pct(q)), hjust = 0, family = font_tesi, size = 3.3, colour = nero) +
  facet_wrap(~ nome) + asse_x +
  scale_colour_identity() +
  scale_y_continuous(limits = c(0, 100), breaks = c(0, 50, 100), labels = function(x) paste0(x, "%")) +
  labs(x = NULL, y = "θ = 0") +
  tema_pannelli +
  theme(axis.text.x = element_blank(), axis.ticks.x = element_blank(),
        panel.grid.major.x = element_blank())

# in basso: gli altri progetti e la prior (etichetta diretta, senza legenda)
etich <- data.frame(nome = factor(levels(cl$nome)[1], levels = levels(cl$nome)),
                    x = -1.05, y = 7.5, xend = -0.62, yend = 5.6)
gb <- ggplot() +
  geom_col(data = isto, aes(x = x, y = q, fill = col), width = 0.085, alpha = 0.9) +
  geom_vline(xintercept = 0, linetype = "dashed", linewidth = 0.35, colour = "#555555") +
  geom_line(data = curva, aes(x = x, y = y), colour = nero, linewidth = 0.7) +
  geom_segment(data = etich, aes(x = x, y = y, xend = xend, yend = yend), linewidth = 0.3, colour = nero) +
  geom_text(data = etich, aes(x = x - 0.03, y = y + 0.4), label = "prior\nnormale", hjust = 1, vjust = 0,
            family = font_tesi, size = 3.1, colour = nero, lineheight = 0.9) +
  facet_wrap(~ nome) + asse_x +
  scale_fill_identity() +
  scale_y_continuous(labels = function(x) paste0(x, "%"), expand = expansion(mult = c(0, 0.05))) +
  labs(x = "θ del costo = ln(effettivo / previsto)", y = "θ ≠ 0 (ogni 0,1)") +
  tema_pannelli +
  theme(strip.text = element_blank(), plot.margin = margin(2, 12, 2, 8))

g <- ga / gb + plot_layout(heights = c(1, 2.4))

# in tesi: 13,5 x 7,4 cm (0,6 cm più alta: lo spazio libero in fondo alla p. 95)
salva_figura(g, "fig_3_4_theta_prior.png", altezza_cm = 7.4, larghezza_cm = 14.485)
