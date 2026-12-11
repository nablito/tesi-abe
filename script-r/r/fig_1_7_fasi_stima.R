# =============================================================================
# Codifica del file: UTF-8
# fig_1_7_fasi_stima.R
# Figura – Momento del progetto in cui i diversi approcci producono la stima
# e tipo di risultato (schema di sintesi del par. 1.2).
# Contenuti: EVM deterministico (Anbari, 2003; GAO, 2020), EVM bayesiano
# (Caron, Ruggeri e Merli, 2013), machine learning su dati EVM (Narbaev et al.,
# 2024; Ottaviani et al., 2025), ABE (questa tesi).
# Le posizioni sull'asse sono qualitative: indicano solo la fase del progetto.
# =============================================================================

source("00_tema_tesi.R")

metodi <- c("EVM deterministico", "EVM bayesiano\n(Caron et al.)",
            "Machine learning\nsu dati EVM", "ABE\n(questa tesi)")
barre <- data.frame(
  metodo = factor(metodi, levels = rev(metodi)),
  inizio = c(1.80, 1.70, 1.80, 0.06),
  fine   = c(3.96, 3.96, 3.96, 1.54),
  testo  = c("una sola stima a finire (EAC)",
             "intervallo; prior dal giudizio degli esperti",
             "stima più accurata sui dati di avanzamento",
             "stima con intervallo;\nprior dalla classe di progetti"),
  colore = c(pal_tesi[["grigio"]], pal_tesi[["ambra"]], pal_tesi[["verde"]],
             pal_tesi[["corallo"]]),
  scritta = c("#333333", "#333333", "white", "white")
)

g <- ggplot(barre) +
  # fasce delle due fasi del progetto
  annotate("rect", xmin = 0, xmax = 1.6, ymin = 0.45, ymax = 4.55,
           fill = "#F3F4F6", colour = NA) +
  annotate("text", x = 0.8, y = 4.85, label = "Prima dell’avvio",
           family = font_tesi, size = 3.6, fontface = "bold", colour = "#333333") +
  annotate("text", x = 2.8, y = 4.85, label = "Esecuzione dei lavori",
           family = font_tesi, size = 3.6, fontface = "bold", colour = "#333333") +
  annotate("segment", x = 1.6, xend = 1.6, y = 0.45, yend = 4.55, linetype = "dashed",
           colour = "#555555", linewidth = 0.5) +
  geom_rect(aes(xmin = inizio, xmax = fine,
                ymin = as.numeric(metodo) - 0.32, ymax = as.numeric(metodo) + 0.32,
                fill = colore)) +
  geom_text(aes(x = (inizio + fine) / 2, y = as.numeric(metodo), label = testo,
                colour = scritta), family = font_tesi, size = 3.0, lineheight = 0.85) +
  scale_fill_identity() +
  scale_colour_identity() +
  scale_y_continuous(breaks = 1:4, labels = rev(metodi), limits = c(0.1, 5.05),
                     expand = expansion(add = 0)) +
  annotate("text", x = 1.6, y = 0.25, label = "avvio dei lavori", family = font_tesi,
           size = 3.3, colour = "#555555") +
  annotate("text", x = 4, y = 0.25, label = "completamento", hjust = 1,
           family = font_tesi, size = 3.3, colour = "#555555") +
  scale_x_continuous(limits = c(0, 4), breaks = NULL, expand = expansion(add = 0.02)) +
  labs(x = NULL, y = NULL) +
  tema_tesi() +
  theme(panel.grid = element_blank(),
        axis.text.y = element_text(hjust = 1, lineheight = 0.9))

salva_figura(g, "fig_1_7_fasi_stima.png", altezza_cm = 6.5)
