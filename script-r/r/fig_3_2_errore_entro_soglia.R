# =============================================================================
# Codifica del file: UTF-8
# Autore: Fabio Frasci
# fig_3_2_errore_entro_soglia.R
# Figura 3.2 – Il costo dei lavori pubblici: quota di progetti entro ogni
# soglia di errore.
# Dati: Nablito ABE v1.0-tesi, data/processed/distribuzione_errore_assoluto.csv
# (errore percentuale assoluto di ogni progetto del test, per metodo).
# Si usano le righe dei lavori pubblici, costo, per la stima naive, la
# baseline e ABE con prior grezza: 14.159 progetti per metodo.
# Per ogni soglia s si calcola la quota di progetti con errore non superiore
# a s. L'asse orizzontale è in scala logaritmica, dallo 0,1% al 100%: i
# progetti con errore nullo della stima naive (29,5%) sono già compresi
# nella quota iniziale della sua curva. Le linee tratteggiate segnano le due
# correzioni (1,74% per ABE, 2,92% per la baseline), dove cambia il metodo
# con la quota più alta; quella punteggiata la soglia del 25% di PRED(25).
# =============================================================================

source("00_tema_tesi.R")

err <- read.csv("distribuzione_errore_assoluto.csv", encoding = "UTF-8")
names(err)[1] <- "macro_classe"               # toglie l'eventuale BOM dal nome
err <- err[err$macro_classe == "lavori_pubblici" & err$metrica == "costo" &
             err$metodo %in% c("naive", "baseline", "abe_grezzo"), ]

nomi <- c(naive = "Stima naive", baseline = "Baseline di classe", abe_grezzo = "ABE")
colori <- c("Stima naive" = "#7A828E", "Baseline di classe" = pal_tesi[["ambra"]],
            "ABE" = pal_tesi[["blu"]])

# soglie su scala logaritmica, più i due punti di salto (le correzioni)
soglie <- sort(unique(c(10^seq(-1, 2, length.out = 1500),
                        1.743679 + c(-1e-6, 1e-6), 2.918386 + c(-1e-6, 1e-6))))
curve <- do.call(rbind, lapply(names(nomi), function(m) {
  x <- sort(err$errore_assoluto_pct[err$metodo == m])
  data.frame(metodo = nomi[[m]], soglia = soglie,
             quota = findInterval(soglie, x) / length(x))
}))
curve$metodo <- factor(curve$metodo, levels = unname(nomi))

riferimenti <- data.frame(x = c(1.743679, 2.918386, 25),
                          tipo = c("tratt", "tratt", "punt"),
                          testo = c("1,7%", "2,9%", "25%"))

g <- ggplot(curve, aes(x = soglia, y = quota, colour = metodo)) +
  geom_vline(data = riferimenti, aes(xintercept = x, linetype = tipo),
             colour = "#8A8F98", linewidth = 0.35, show.legend = FALSE) +
  geom_text(data = riferimenti, aes(x = x, y = 0.985, label = testo), inherit.aes = FALSE,
            family = font_tesi, size = 2.7, colour = "#000000", hjust = -0.12, vjust = 1) +
  geom_line(linewidth = 0.75) +
  scale_linetype_manual(values = c(tratt = "dashed", punt = "dotted")) +
  scale_colour_manual(values = colori) +
  scale_x_log10(breaks = c(0.1, 0.3, 1, 3, 10, 30, 100),
                labels = function(b) paste0(format(b, decimal.mark = ",", drop0trailing = TRUE), "%")) +
  scale_y_continuous(labels = function(b) paste0(format(100 * b, decimal.mark = ","), "%"),
                     breaks = seq(0, 1, by = 0.2)) +
  coord_cartesian(xlim = c(0.1, 100), ylim = c(0, 1), expand = FALSE) +
  labs(x = "Soglia di errore (scala logaritmica)", y = "Progetti con errore entro la soglia") +
  tema_tesi(base_size = 10) +
  theme(legend.margin = margin(0, 0, 0, 0), legend.box.spacing = unit(0.15, "cm"),
        plot.margin = margin(8, 12, 3, 8))

# Testo ingrandito come in tesi: eseguire con Sys.setenv(FIG_K = "1.1")
salva_figura(g, "fig_3_2_errore_entro_soglia.png", altezza_cm = 7.2, larghezza_cm = 13.819)
