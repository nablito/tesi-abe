# =============================================================================
# Codifica del file: UTF-8
# Autore: Fabio Frasci
# fig_3_9_verifiche_costo.R
# Figura 3.9 – Il costo dei lavori pubblici nel test principale e nelle due
# verifiche: MdAPE dei tre metodi e quota di progetti con costo effettivo
# identico al previsto.
# Dati: verifiche_lavori_pubblici.csv, con i valori riportati nel testo:
# par. 3.2 per il test principale (14.159 progetti), par. 3.4 per i soli
# progetti conclusi (11.156 progetti di test) e per i nuovi progetti dei dati
# al 31/08/2026 (870 lavori pubblici).
# Pannello di sinistra: MdAPE su scala logaritmica, un punto per metodo
# (internamente la x vale 100 + log10(MdAPE)).
# Pannello di destra: quota di progetti con costo effettivo identico al
# previsto, su cui la stima naive è esatta.
# =============================================================================

source("00_tema_tesi.R")

v <- read.csv("verifiche_lavori_pubblici.csv", encoding = "UTF-8", stringsAsFactors = FALSE)
names(v)[1] <- "situazione"
liv   <- c("Test principale", "Soli progetti conclusi", "Nuovi progetti dei dati di agosto")
etich <- c("Test principale\n(14.159 progetti)", "Soli progetti conclusi\n(11.156 progetti)",
           "Nuovi progetti dei dati\ndi agosto (870 progetti)")
v$riga <- 4 - match(v$situazione, liv)                 # 3 in alto, 1 in basso
nomi <- c(naive = "Stima naive", baseline = "Baseline di classe", abe = "ABE")
v$metodo <- factor(nomi[v$metodo], levels = unname(nomi))
v$y <- v$riga + c(0.24, 0, -0.24)[as.integer(v$metodo)]   # un rigo per metodo

pan <- c("MdAPE del costo\n(scala logaritmica)", "Progetti con costo\nidentico al previsto")
punti <- data.frame(pannello = factor(pan[1], levels = pan), x = 100 + log10(v$mdape_pct), y = v$y,
                    metodo = v$metodo, lab = v$etichetta_mdape)
q <- unique(v[, c("riga", "quota_costo_uguale_previsto_pct")])
barre <- data.frame(pannello = factor(pan[2], levels = pan), riga = q$riga,
                    x = q$quota_costo_uguale_previsto_pct,
                    lab = paste0(formatC(q$quota_costo_uguale_previsto_pct, format = "f", digits = 1,
                                         decimal.mark = ","), "%"))
limiti <- data.frame(pannello = factor(pan, levels = pan), x = c(100 + log10(0.25), 0), y = 2)
limiti2 <- data.frame(pannello = factor(pan, levels = pan), x = c(100 + log10(70), 50), y = 2)

colori <- c("Stima naive" = "#7A828E", "Baseline di classe" = pal_tesi[["ambra"]], "ABE" = pal_tesi[["blu"]])
forme  <- c("Stima naive" = 16, "Baseline di classe" = 15, "ABE" = 17)

num <- function(z) formatC(z, format = "fg", decimal.mark = ",")
# sul pannello di sinistra la x vale 100 + log10(MdAPE), per distinguerla dalla quota
rompi <- function(lim) if (min(lim) > 50) 100 + log10(c(0.3, 1, 3, 10, 30)) else c(0, 20, 40)
etic  <- function(b) vapply(b, function(z) if (is.na(z)) "" else if (z > 50) paste0(num(signif(10^(z - 100), 2)), "%")
                            else paste0(z, "%"), "")

g <- ggplot() +
  geom_blank(data = limiti, aes(x = x, y = y)) + geom_blank(data = limiti2, aes(x = x, y = y)) +
  geom_rect(data = barre, aes(xmin = 0, xmax = x, ymin = riga - 0.3, ymax = riga + 0.3),
            fill = pal_tesi[["grigio"]]) +
  geom_text(data = barre, aes(x = x, y = riga, label = lab), family = font_tesi, size = 2.9,
            hjust = -0.15, colour = "#000000") +
  geom_point(data = punti, aes(x = x, y = y, colour = metodo, shape = metodo), size = 2.4) +
  geom_text(data = punti, aes(x = x, y = y, label = lab), family = font_tesi,
            size = 2.7, hjust = -0.3, colour = "#000000") +
  facet_wrap(~ pannello, scales = "free_x") +
  scale_x_continuous(breaks = rompi, labels = etic, expand = expansion(mult = c(0, 0.02))) +
  scale_y_continuous(breaks = 3:1, labels = etich, limits = c(0.6, 3.4), expand = c(0, 0)) +
  scale_colour_manual(values = colori) + scale_shape_manual(values = forme) +
  labs(x = NULL, y = NULL) +
  tema_tesi(base_size = 10) +
  theme(panel.grid.major.y = element_blank(), panel.grid.minor = element_blank(),
        panel.spacing.x = unit(0.8, "cm"), strip.text = element_text(colour = "#000000"),
        legend.margin = margin(0, 0, 0, 0), legend.box.spacing = unit(0.15, "cm"))

# Testo ingrandito come in tesi: eseguire con Sys.setenv(FIG_K = "1.1")
salva_figura(g, "fig_3_9_verifiche_costo.png", altezza_cm = 9.5, larghezza_cm = 14.531)
