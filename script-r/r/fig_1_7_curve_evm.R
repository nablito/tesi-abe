# =============================================================================
# Codifica del file: UTF-8
# Autore: Fabio Frasci
# fig_1_7_curve_evm.R
# Figura 1.7 – Curve PV, EV e AC di un progetto illustrativo e stime al
# completamento (EAC) ottenute con tre formule deterministiche diverse.
# Valori alla data di controllo (BAC = 100, PV = 50, EV = 40, AC = 60, quindi
# CPI = 0,67 e SPI = 0,80) e formule EAC: esempio di Anbari (2003), pp. 13-17.
# Sono illustrativi la forma delle curve e i tempi (20 mesi, controllo al mese 10).
# =============================================================================

source("00_tema_tesi.R")

BAC <- 100; durata <- 20; oggi <- 10

# Curva a S del valore pianificato (logistica normalizzata tra 0 e BAC)
curva_s <- function(t, T) {
  f <- function(x) 1 / (1 + exp(-10 * (x / T - 0.5)))
  BAC * (f(t) - f(0)) / (f(T) - f(0))
}
mesi <- seq(0, durata, by = 0.25)
pv <- data.frame(mese = mesi, valore = curva_s(mesi, durata), serie = "PV (pianificato)")

# Alla data di controllo: PV = 50, SPI = 0,80 -> EV = 40; CPI = 0,67 -> AC = 60
pv_oggi <- curva_s(oggi, durata)
ev_oggi <- 0.80 * pv_oggi
ac_oggi <- ev_oggi / (2 / 3)
m_oggi  <- seq(0, oggi, by = 0.25)
ev <- data.frame(mese = m_oggi, valore = curva_s(m_oggi, durata) * ev_oggi / pv_oggi,
                 serie = "EV (lavoro svolto)")
ac <- data.frame(mese = m_oggi, valore = curva_s(m_oggi, durata) * ac_oggi / pv_oggi,
                 serie = "AC (costo effettivo)")
curve <- rbind(pv, ev, ac)
curve$serie <- factor(curve$serie, levels = c("PV (pianificato)", "EV (lavoro svolto)",
                                              "AC (costo effettivo)"))

CPI <- ev_oggi / ac_oggi; SPI <- ev_oggi / pv_oggi
eac <- data.frame(
  formula = c("AC + BAC − EV", "BAC / CPI", "BAC / (CPI × SPI)"),
  valore  = c(ac_oggi + BAC - ev_oggi, BAC / CPI, BAC / (CPI * SPI)),
  fine    = c(durata, durata, durata / SPI)
)

g <- ggplot() +
  # ventaglio tra la stima al completamento più bassa e quella più alta
  annotate("polygon",
           x = c(oggi, durata, max(eac$fine), oggi),
           y = c(ac_oggi, min(eac$valore), max(eac$valore), ac_oggi),
           fill = pal_tesi[["corallo"]], alpha = 0.12) +
  geom_segment(data = eac, aes(x = oggi, y = ac_oggi, xend = fine, yend = valore),
               linetype = "dashed", colour = pal_tesi[["corallo"]], linewidth = 0.6) +
  geom_point(data = eac, aes(fine, valore), colour = pal_tesi[["corallo"]], size = 2.6) +
  geom_text(data = eac, aes(fine, valore,
                            label = paste0("EAC = ", formula, " = ", format(round(valore, 1), nsmall = 1, decimal.mark = ","))),
            hjust = 0, nudge_x = 0.8, nudge_y = c(0, -9, 0), family = font_tesi, size = 3.1, colour = "#000000") +
  geom_hline(yintercept = BAC, linetype = "dotted", colour = "#777777") +
  annotate("text", x = 0.3, y = BAC + 7, label = "BAC = 100", hjust = 0,
           family = font_tesi, size = 3.2, colour = "#000000") +
  geom_vline(xintercept = oggi, linetype = "dotted", colour = "#777777") +
  annotate("text", x = oggi - 0.3, y = 182, label = "Data di controllo",
           hjust = 1, family = font_tesi, size = 3.2, colour = "#000000") +
  geom_line(data = curve, aes(mese, valore, colour = serie), linewidth = 1.1) +
  scale_colour_manual(values = c(pal_tesi[["blu"]], pal_tesi[["verde"]], pal_tesi[["ambra"]])) +
  scale_x_continuous(breaks = seq(0, 25, 5), limits = c(0, 41.3),
                     expand = expansion(mult = c(0, 0))) +
  scale_y_continuous(labels = num_it, limits = c(0, 195), expand = expansion(mult = c(0, 0.02))) +
  labs(x = "Tempo (mesi)", y = "Valore cumulato (migliaia di euro)") +
  tema_tesi()

salva_figura(g, "fig_1_7_curve_evm.png", altezza_cm = 8.2, larghezza_cm = 13.759)
