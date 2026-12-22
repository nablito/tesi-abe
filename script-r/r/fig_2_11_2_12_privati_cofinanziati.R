# =============================================================================
# Codifica del file: UTF-8
# Autore: Fabio Frasci
# fig_2_11_2_12_privati_cofinanziati.R
# Figura 2.11 – Gli investimenti privati cofinanziati: composizione per tipo di beneficiario.
# Figura 2.12 – Il costo effettivo rispetto al previsto, con e senza quota privata.
# (fino alla v34 erano i pannelli (a) e (b) di un'unica Figura 2.11)
# Dati: conteggi dell'autore su OpenCoesione (dati al 30/04/2026), dataset di
# lavoro (1.359.176 progetti), classe degli investimenti privati cofinanziati
# (710.610 progetti); file fig_2_11a_composizione.csv e fig_2_11b_theta_ecdf.csv
# (già fig_2_13a/b), prodotti da conteggi_par_2_2.py.
# Pacchetti: ggplot2, scales, patchwork
# =============================================================================

source("00_tema_tesi.R")
library(patchwork)

num <- label_number(big.mark = ".", decimal.mark = ",")
pc1 <- function(x) paste0(label_number(accuracy = 0.1, decimal.mark = ",")(100 * x), "%")
meno <- function(x) gsub("-", "−", x)              # segno meno tipografico
nero <- "#000000"

# ---------------------------------------------------------------- (a) composizione
a <- read.csv("fig_2_11a_composizione.csv", encoding = "UTF-8")
a$benef <- factor(a$benef, levels = c("privato", "misto", "pubblico", "sconosciuto"),
                  labels = c("Privato", "Misto", "Pubblico", "Non ricavabile"))
a <- a[order(a$natura_breve, a$benef), ]
tot <- tapply(a$n, a$natura_breve, sum)
a$q    <- a$n / tot[a$natura_breve]
a$xmax <- ave(a$q, a$natura_breve, FUN = cumsum); a$xmin <- a$xmax - a$q
a$y    <- ifelse(a$natura_breve == "Incentivi a unità produttive", 2, 1)
a$xc   <- (a$xmin + a$xmax) / 2
hb <- 0.27                                          # metà altezza delle barre

grandi  <- a[a$q >= 0.10, ]
piccole <- a[a$q <  0.10, ]
# le quote piccole: etichetta sopra la barra, di fianco a una lineetta ad angolo
# che parte dalla quota e si ferma prima del numero
piccole$verso <- ifelse(piccole$benef == "Misto", -1, 1)
piccole$xl <- piccole$xc + 0.022 * piccole$verso      # fine della lineetta
piccole$xt <- piccole$xc + 0.030 * piccole$verso      # inizio del numero
piccole$yl <- piccole$y + hb + 0.17

righe <- unique(a[, c("natura_breve", "y", "quota_con_privato")])
righe$nome <- paste0(sub(" ad ", "\nad ", sub(" a ", "\na ", righe$natura_breve)),
                     "\n(", num(tot[righe$natura_breve]), " progetti)")
righe$nota <- paste0("con quota privata: ", pc1(righe$quota_con_privato), " dei progetti")

col_benef <- c("Privato" = pal_tesi[["blu"]], "Misto" = pal_tesi[["ambra"]],
               "Pubblico" = pal_tesi[["verde"]], "Non ricavabile" = pal_tesi[["grigio"]])

ga <- ggplot(a) +
  geom_rect(aes(xmin = xmin, xmax = xmax, ymin = y - hb, ymax = y + hb, fill = benef)) +
  geom_text(data = grandi, aes(x = xc, y = y, label = pc1(q),
                               colour = benef == "Non ricavabile"),
            family = font_tesi, size = 3.2, show.legend = FALSE) +
  scale_colour_manual(values = c(`TRUE` = nero, `FALSE` = "white"), guide = "none") +
  geom_segment(data = piccole, aes(x = xc, xend = xc, y = y + hb, yend = yl),
               linewidth = 0.3, colour = nero, lineend = "square") +
  geom_segment(data = piccole, aes(x = xc, xend = xl, y = yl, yend = yl),
               linewidth = 0.3, colour = nero, lineend = "square") +
  geom_text(data = piccole, aes(x = xt, y = yl, label = pc1(q), hjust = (1 - verso) / 2),
            family = font_tesi, size = 2.9, colour = nero) +
  geom_text(data = righe, aes(x = 1, y = y - hb - 0.13, label = nota),
            hjust = 1, family = font_tesi, size = 2.9, colour = nero) +
  scale_fill_manual(values = col_benef, name = NULL) +
  scale_y_continuous(breaks = righe$y, labels = righe$nome, expand = expansion(add = 0.05)) +
  scale_x_continuous(breaks = seq(0, 1, 0.25), labels = function(x) paste0(100 * x, "%"),
                     expand = expansion(mult = c(0, 0.02))) +
  coord_cartesian(ylim = c(0.5, 2.6), clip = "off") +
  labs(x = "Quota di progetti", y = NULL) +
  guides(fill = guide_legend(nrow = 1, keywidth = unit(9, "pt"), keyheight = unit(9, "pt"))) +
  tema_tesi(base_size = 10.5) +
  theme(panel.grid.major.y = element_blank(), panel.grid.major.x = element_blank(),
        axis.text.y = element_text(size = 9.5, colour = nero, lineheight = 0.9),
        axis.line.x = element_line(colour = nero, linewidth = 0.3),
        axis.ticks.x = element_line(colour = nero, linewidth = 0.3),
        plot.title = element_text(size = 10, hjust = 0, colour = nero, margin = margin(b = 6)),
        plot.title.position = "plot",
        legend.text = element_text(size = 9.5, colour = nero),
        legend.position = "bottom", legend.margin = margin(0, 0, 0, 0),
        legend.box.spacing = unit(2, "pt"), axis.title.x = element_text(margin = margin(t = 2)))

# ---------------------------------------------------------------- (b) distribuzione di theta
b <- read.csv("fig_2_11b_theta_ecdf.csv", encoding = "UTF-8")
nb <- tapply(b$n, b$gruppo, max)
liv <- c("Senza quota privata", "Con quota privata")
q_pub <- -0.7246                                    # logaritmo della quota pubblica mediana (48,5%)
voci <- c(paste0(liv, " (", num(nb[liv]), ")"),
          "effettivo = previsto (θ = 0)", "quota pubblica mediana, 48,5% (θ = −0,72)")
b$serie <- factor(paste0(b$gruppo, " (", num(nb[b$gruppo]), ")"), levels = voci)
vl <- data.frame(x = c(0, q_pub), serie = factor(voci[3:4], levels = voci))
col_b <- setNames(c(pal_tesi[["blu"]], pal_tesi[["corallo"]], "#C8891A", pal_tesi[["verde"]]), voci)
lt_b  <- setNames(c("solid", "solid", "dotted", "dotted"), voci)
lw_b  <- setNames(c(1.0, 1.0, 0.8, 0.8), voci)

gb <- ggplot() +
  geom_line(data = b, aes(x = theta, y = quota, colour = serie, linetype = serie, linewidth = serie)) +
  geom_vline(data = vl, aes(xintercept = x, colour = serie, linetype = serie, linewidth = serie),
             key_glyph = "path") +
  scale_colour_manual(values = col_b, breaks = voci, name = NULL, drop = FALSE) +
  scale_linetype_manual(values = lt_b, breaks = voci, name = NULL, drop = FALSE) +
  scale_linewidth_manual(values = lw_b, breaks = voci, name = NULL, drop = FALSE) +
  scale_x_continuous(breaks = -3:1, labels = c("−3", "−2", "−1", "0", "+1")) +
  scale_y_continuous(breaks = seq(0, 1, 0.25), labels = function(x) paste0(100 * x, "%")) +
  coord_cartesian(xlim = c(-3, 1.2), ylim = c(0, 1)) +
  labs(x = "θ = ln(effettivo / previsto), costo", y = "Progetti con θ ≤ x") +
  guides(colour = guide_legend(ncol = 2, byrow = TRUE, keywidth = unit(18, "pt"))) +
  tema_tesi(base_size = 10.5) +
  theme(axis.line = element_line(colour = nero, linewidth = 0.3),
        legend.position = "bottom",
        legend.text = element_text(size = 9.5, colour = nero),
        legend.key.spacing.y = unit(1, "pt"), legend.key.spacing.x = unit(10, "pt"),
        legend.key.height = unit(9, "pt"), legend.margin = margin(0, 0, 0, 0),
        legend.box.spacing = unit(2, "pt"), axis.title.x = element_text(margin = margin(t = 2)))

salva_figura(ga, "fig_2_11_composizione_beneficiari.png", altezza_cm = 5.0, larghezza_cm = 14.003)
salva_figura(gb, "fig_2_12_theta_quota_privata.png", altezza_cm = 5.4, larghezza_cm = 14.097)
