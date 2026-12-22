# =============================================================================
# Codifica del file: UTF-8
# Autore: Fabio Frasci
# fig_1_8_mape_evm_xgboost.R
# Figura 1.8 – MAPE della stima al completamento basata sul CPI e di un modello XGBoost
# nelle fasi iniziale e finale di 110 progetti reali.
# Dati: Narbaev et al. (2024), Table 4, p. 4382. Per XGBoost è riportato
# l'intervallo tra il valore minimo e massimo delle diverse configurazioni.
# =============================================================================

source("00_tema_tesi.R")

# Percentuali con due decimali e virgola
pct2 <- function(x) paste0(format(x, nsmall = 2, decimal.mark = ","), "%")

fasi <- c("Fase iniziale\n(1-29% di avanzamento)", "Fase finale\n(70-95% di avanzamento)")
evm <- data.frame(fase = fasi, mape = c(17.43, 14.35))
xgb <- data.frame(fase = fasi, minimo = c(6.53, 6.22), massimo = c(9.70, 8.28))
evm$fase <- factor(evm$fase, levels = rev(fasi))
xgb$fase <- factor(xgb$fase, levels = rev(fasi))

g <- ggplot() +
  geom_segment(data = merge(evm, xgb), aes(x = massimo, xend = mape, y = fase, yend = fase),
               colour = pal_tesi[["grigio"]], linewidth = 1.2) +
  geom_segment(data = xgb, aes(x = minimo, xend = massimo, y = fase, yend = fase,
                               colour = "XGBoost con indicatori EVM (intervallo)"),
               linewidth = 6, lineend = "butt") +
  geom_point(data = evm, aes(mape, fase, colour = "EAC basato sul CPI"), size = 5) +
  geom_text(data = evm, aes(mape, fase, label = pct2(mape)),
            nudge_y = 0.22, family = font_tesi, size = 3.6, colour = "#000000") +
  geom_text(data = xgb, aes((minimo + massimo) / 2, fase,
                            label = paste0(format(minimo, nsmall = 2, decimal.mark = ","), "–", pct2(massimo))),
            nudge_y = 0.22, family = font_tesi, size = 3.6, colour = "#000000") +
  # etichette dirette al posto della legenda (solo sulla prima riga)
  annotate("text", x = 17.43, y = 2 - 0.25, label = "EAC basato sul CPI",
           family = font_tesi, size = 3.2, colour = pal_tesi[["corallo"]]) +
  annotate("text", x = (6.53 + 9.70) / 2, y = 2 - 0.25, label = "XGBoost (intervallo)",
           family = font_tesi, size = 3.2, colour = pal_tesi[["verde"]]) +
  scale_colour_manual(values = c("EAC basato sul CPI" = pal_tesi[["corallo"]],
                                 "XGBoost con indicatori EVM (intervallo)" = pal_tesi[["verde"]]),
                      guide = "none") +
  scale_x_continuous(labels = function(x) paste0(x, "%"), limits = c(0, 20),
                     expand = expansion(mult = c(0, 0.02))) +
  labs(x = "Errore percentuale assoluto medio (MAPE)", y = NULL) +
  tema_tesi() +
  theme(panel.grid.major.y = element_blank())

salva_figura(g, "fig_1_8_mape_evm_xgboost.png", altezza_cm = 6.8, larghezza_cm = 13.564)
