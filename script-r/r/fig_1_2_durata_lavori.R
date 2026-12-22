# =============================================================================
# Codifica del file: UTF-8
# Autore: Fabio Frasci
# fig_1_2_durata_lavori.R
# Figura 1.2 – Durata media delle opere del PNRR dall'aggiudicazione al collaudo,
# per classe di importo.
# Dati: Corte dei conti (2026), Relazione sullo stato di attuazione del PNRR,
# Tavola 2, p. 176 (totale delle fasi, dall'aggiudicazione al collaudo).
# =============================================================================

source("00_tema_tesi.R")

durata <- data.frame(
  classe = c("Fino a 1 mln €", "Da 1 a 2 mln €", "Da 2 a 5 mln €", "Oltre 5 mln €"),
  giorni = c(543, 783, 928, 1125)
)
durata$classe <- factor(durata$classe, levels = durata$classe)
durata$anni   <- durata$giorni / 365

g <- ggplot(durata, aes(classe, giorni, fill = giorni)) +
  geom_col(width = 0.62) +
  geom_text(aes(label = paste0(num_it(giorni), " giorni\n(",
                               num_it(round(anni, 1)), " anni)")),
            vjust = -0.25, family = font_tesi, size = 3.6, lineheight = 0.9,
            colour = "#000000") +
  scale_fill_gradient(low = pal_tesi[["verde"]], high = pal_tesi[["blu"]],
                      guide = "none") +
  scale_y_continuous(labels = num_it, limits = c(0, 1350),
                     expand = expansion(mult = c(0, 0.02))) +
  labs(x = "Classe di importo dell'opera", y = "Durata media (giorni)") +
  tema_tesi() +
  theme(panel.grid.major.x = element_blank())

salva_figura(g, "fig_1_2_durata_lavori.png", altezza_cm = 7.7, larghezza_cm = 13.707)
