# =============================================================================
# Codifica del file: UTF-8
# fig_2_16_theta_prior.R
# Figura 2.16 – La distribuzione di θ del costo nelle tre classi e la prior
# normale.
# Dati: Nablito ABE v1.0-tesi, data/processed/theta_distribuzioni.csv
# (θ = ln(effettivo/previsto) per ogni progetto del dataset di lavoro,
# 1.359.176 righe per il costo) e data/processed/abe_grezzo_parametri.csv
# (media e varianza di θ sul train: la prior di ABE, Tabella 2.4).
# Istogramma con intervalli di ampiezza 0,1 centrati sullo zero, espresso
# come quota dei progetti della classe; l'asse verticale è tagliato al 20%
# e la barra che contiene lo zero, molto più alta, porta scritta la quota
# dei progetti con θ esattamente pari a zero (effettivo uguale al previsto:
# 29,9%, 75,5% e 61,2%, come nei conteggi del par. 2.3). L'asse orizzontale va da −3 a
# 1,5: restano fuori dal riquadro 2.476 progetti (2.404 sotto −3, 72 sopra
# 1,5), che entrano comunque nel calcolo delle quote.
# =============================================================================

source("00_tema_tesi.R")

theta <- read.csv("theta_distribuzioni.csv", encoding = "UTF-8")
names(theta)[1] <- "macro_classe"            # toglie l'eventuale BOM dal nome
theta <- theta[theta$metrica == "costo", ]
prior <- read.csv("abe_grezzo_parametri.csv", encoding = "UTF-8")
names(prior)[1] <- "macro_classe"
prior <- prior[prior$metrica == "costo", ]

nomi <- c(lavori_pubblici = "Lavori pubblici",
          investimenti_privati_cofinanziati = "Investimenti privati cofinanziati",
          servizi = "Servizi")
colori <- c("Lavori pubblici" = pal_tesi[["corallo"]],
            "Investimenti privati cofinanziati" = pal_tesi[["blu"]],
            "Servizi" = pal_tesi[["verde"]])
livelli <- unname(nomi)

ampiezza <- 0.1
bordi <- seq(-30.05, 30.05, by = ampiezza)   # intervalli centrati sullo zero
barre <- do.call(rbind, lapply(names(nomi), function(k) {
  x <- theta$theta[theta$macro_classe == k]
  h <- hist(x, breaks = bordi, plot = FALSE)
  data.frame(classe = nomi[[k]], centro = h$mids, quota = h$counts / length(x))
}))
barre$classe <- factor(barre$classe, levels = livelli)
barre <- barre[barre$centro >= -3 & barre$centro <= 1.5, ]

zeri <- do.call(rbind, lapply(names(nomi), function(k) {
  x <- theta$theta[theta$macro_classe == k]
  data.frame(classe = nomi[[k]], quota_zero = mean(x == 0))
}))
zeri$classe <- factor(zeri$classe, levels = livelli)
zeri$etichetta <- paste0("barra in zero tagliata\nθ = 0: ", format(round(100 * zeri$quota_zero, 1),
                          nsmall = 1, decimal.mark = ","), "%")

griglia <- seq(-3, 1.5, by = 0.01)
curve <- do.call(rbind, lapply(seq_len(nrow(prior)), function(i) {
  data.frame(classe = nomi[[prior$macro_classe[i]]], x = griglia,
             y = dnorm(griglia, prior$mu[i], sqrt(prior$sigma_classe2[i])) * ampiezza)
}))
curve$classe <- factor(curve$classe, levels = livelli)

tetto <- 0.20
g <- ggplot() +
  geom_col(data = barre, aes(x = centro, y = pmin(quota, tetto), fill = classe),
           width = ampiezza * 0.92, alpha = 0.75) +
  geom_line(data = curve, aes(x = x, y = y), colour = "#333333", linewidth = 0.5) +
  geom_label(data = zeri, aes(x = -2.9, y = tetto * 0.97, label = etichetta),
             hjust = 0, vjust = 1, lineheight = 0.95, family = font_tesi, size = 2.7, colour = "#333333",
             fill = "white", linewidth = 0, label.padding = unit(0.08, "lines")) +
  facet_wrap(~ classe, ncol = 3, labeller = label_wrap_gen(width = 22)) +
  scale_fill_manual(values = colori, guide = "none") +
  scale_x_continuous(breaks = c(-3, -2, -1, 0, 1),
                     labels = function(b) format(b, decimal.mark = ",")) +
  scale_y_continuous(labels = function(b) paste0(format(100 * b, decimal.mark = ","), "%"),
                     breaks = seq(0, tetto, by = 0.05)) +
  coord_cartesian(xlim = c(-3, 1.5), ylim = c(0, tetto), expand = FALSE) +
  labs(x = "θ del costo (intervalli di ampiezza 0,1)", y = "Quota dei progetti") +
  tema_tesi(base_size = 10) +
  theme(panel.spacing.x = unit(0.5, "cm"))

salva_figura(g, "fig_2_16_theta_prior.png", altezza_cm = 6.8)
