# =============================================================================
# Codifica del file: UTF-8
# fig_2_12_imbuto_filtri.R
# Figura 2.12 – Dal dataset grezzo al dataset di lavoro: i filtri.
# Dati: Nablito ABE v1.0-tesi, data/processed/tabella_pipeline_filtri.csv
# (righe dopo ogni filtro) e, per l'ultima barra, le righe per macro-classe
# (registro di metodologia di ABE, sezione «Filtri applicati», metodologia
# disponibile su richiesta; confermate da un conteggio dell'autore). Il campione da 9.000 righe, solo per i test, non compare.
# =============================================================================

source("00_tema_tesi.R")

imbuto <- read.csv("tabella_pipeline_filtri.csv", encoding = "UTF-8")
imbuto <- imbuto[imbuto$step != "campione_finale", ]
imbuto$nome <- c("Dataset grezzo", "Date e costi validi", "Coerenza temporale", "Natura del progetto")
imbuto$y <- rev(seq_len(nrow(imbuto)))
tot <- imbuto$n_righe[1]
imbuto$meta <- imbuto$n_righe / tot / 2
num <- label_number(big.mark = ".", decimal.mark = ",")
pct <- label_number(accuracy = 0.1, decimal.mark = ",", suffix = "%")

classi <- data.frame(classe = c("Lavori pubblici", "Investimenti privati cofinanziati", "Servizi"),
                     n = c(70796, 710610, 577770))
classi$classe <- factor(classi$classe, levels = classi$classe)
ultima <- imbuto[nrow(imbuto), ]
classi$xmax <- -ultima$meta + cumsum(classi$n) / tot
classi$xmin <- classi$xmax - classi$n / tot
colori_classi <- c("Lavori pubblici" = pal_tesi[["corallo"]],
                   "Investimenti privati cofinanziati" = pal_tesi[["blu"]],
                   "Servizi" = pal_tesi[["verde"]])

scarti <- data.frame(y = imbuto$y[-1] + 0.5,
                     testo = c("− 397.418 (date o costi mancanti)",
                               "− 12.130 (fine prima dell’inizio)",
                               "− 86.506 (altre nature)"))

g <- ggplot() +
  geom_rect(data = imbuto[-nrow(imbuto), ],
            aes(xmin = -meta, xmax = meta, ymin = y - 0.32, ymax = y + 0.32),
            fill = pal_tesi[["grigio"]]) +
  geom_rect(data = classi,
            aes(xmin = xmin, xmax = xmax, ymin = ultima$y - 0.32, ymax = ultima$y + 0.32, fill = classe)) +
  geom_text(data = imbuto, aes(x = 0, y = y, label = paste0(num(n_righe), " (", pct(pct_su_totale), ")")),
            family = font_tesi, size = 3.3,
            colour = ifelse(seq_len(nrow(imbuto)) == nrow(imbuto), "white", "#333333")) +
  geom_text(data = imbuto, aes(x = -0.52, y = y, label = nome), hjust = 1,
            family = font_tesi, size = 3.3, colour = "#333333") +
  geom_text(data = scarti, aes(x = 0.52, y = y, label = testo), hjust = 0,
            family = font_tesi, size = 3.0, colour = "#666666") +
  scale_fill_manual(values = colori_classi,
                    labels = paste0(levels(classi$classe), " (", num(classi$n), ")")) +
  coord_cartesian(xlim = c(-0.95, 1.1), clip = "off") +
  guides(fill = guide_legend(nrow = 2, byrow = TRUE)) +
  tema_tesi() +
  theme(axis.text = element_blank(), axis.title = element_blank(),
        panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        legend.position = "bottom")

salva_figura(g, "fig_2_12_imbuto_filtri.png", altezza_cm = 7.5)
