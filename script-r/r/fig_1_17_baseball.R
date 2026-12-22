# =============================================================================
# Codifica del file: UTF-8
# Autore: Fabio Frasci
# fig_1_17_baseball.R
# Figura 1.17 – Shrinkage di James-Stein sulle medie di battuta di 18 giocatori.
# Dati: Efron e Hastie (2016), Table 7.1, p. 95: media su 90 turni di battuta
# (i primi 45 della stagione 1970 più 45 simulati, p. 105; colonna MLE), stima di
# James-Stein (JS) e media nel resto della stagione (colonna TRUTH). Il giocatore 2 è Roberto Clemente (p. 103).
# =============================================================================

source("00_tema_tesi.R")

mle   <- c(.345, .333, .322, .311, .289, .289, .278, .255, .244,
           .233, .233, .222, .222, .222, .211, .211, .200, .145)
js    <- c(.283, .279, .276, .272, .265, .264, .261, .253, .249,
           .245, .245, .242, .241, .241, .238, .238, .234, .212)
vero  <- c(.298, .346, .222, .276, .263, .273, .303, .270, .230,
           .264, .264, .210, .256, .269, .316, .226, .285, .200)
gioc  <- 1:18

# controllo: errori quadratici totali riportati dalla fonte (.0425 e .0218);
# con i valori della tabella, arrotondati a tre decimali, JS risulta .0219
sse_mle <- sum((mle - vero)^2); sse_js <- sum((js - vero)^2)
print(round(c(MLE = sse_mle, JS = sse_js), 4))

livelli <- c(3, 2, 1)   # posizione verticale: MLE in alto, JS al centro, vero in basso
seg <- data.frame(x = mle, xend = js, y = livelli[1], yend = livelli[2],
                  clemente = gioc == 2)
punti <- data.frame(x = c(mle, js, vero), y = rep(livelli, each = 18),
                    clemente = rep(gioc == 2, 3))
num3 <- label_number(accuracy = 0.001, decimal.mark = ",")

g <- ggplot() +
  geom_vline(xintercept = mean(mle), colour = pal_tesi[["grigio"]], linewidth = 0.6) +
  # shrinkage: dalla media su 90 turni alla stima di James-Stein
  geom_segment(data = subset(seg, !clemente), aes(x = x, xend = xend, y = y, yend = yend),
               colour = pal_tesi[["blu"]], linewidth = 0.5, alpha = 0.7) +
  geom_segment(data = subset(seg, clemente), aes(x = x, xend = xend, y = y, yend = yend),
               colour = pal_tesi[["corallo"]], linewidth = 1) +
  # per Clemente anche lo scarto tra la stima e il valore vero
  annotate("segment", x = js[2], xend = vero[2], y = livelli[2], yend = livelli[3],
           colour = pal_tesi[["corallo"]], linewidth = 1, linetype = "dashed") +
  geom_point(data = subset(punti, !clemente), aes(x, y), colour = pal_tesi[["blu"]], size = 2) +
  geom_point(data = subset(punti, clemente), aes(x, y), colour = pal_tesi[["corallo"]], size = 2.8) +
  annotate("text", x = vero[2] + 0.002, y = 0.75, hjust = 1, label = "Clemente",
           family = font_tesi, size = 3.4, colour = pal_tesi[["corallo"]], fontface = "bold") +
  annotate("text", x = mean(mle), y = 3.38, family = font_tesi, size = 3.2,
           colour = "#000000", label = paste0("media del gruppo: ", num3(mean(mle)))) +
  scale_y_continuous(breaks = livelli, limits = c(0.65, 3.45),
                     labels = c("Media su\n90 turni", "Stima di\nJames-Stein",
                                "Media nel resto\ndella stagione")) +
  scale_x_continuous(labels = num3, breaks = seq(0.15, 0.35, 0.05)) +
  labs(x = "Media di battuta", y = NULL) +
  tema_tesi() +
  theme(panel.grid.major.y = element_blank(), panel.grid.minor = element_blank())

salva_figura(g, "fig_1_17_baseball.png", altezza_cm = 6.6, larghezza_cm = 13.593)
