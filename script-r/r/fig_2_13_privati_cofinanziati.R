# =============================================================================
# Codifica del file: UTF-8
# fig_2_13_privati_cofinanziati.R
# Figura 2.13 – Gli investimenti privati cofinanziati: (a) composizione della
# classe; (b) costo effettivo rispetto al previsto, con e senza quota privata.
# Dati: conteggi dell'autore su OpenCoesione (dati al 30/04/2026), dataset di
# lavoro (1.359.176 progetti), classe degli investimenti privati cofinanziati
# (710.610 progetti); file fig_2_13a_composizione.csv e fig_2_13b_theta_ecdf.csv,
# prodotti da conteggi_par_2_2.py (codice disponibile su richiesta).
# =============================================================================

source("00_tema_tesi.R")
library(grid)

num <- label_number(big.mark = ".", decimal.mark = ",")
pc  <- label_number(accuracy = 0.1, decimal.mark = ",", suffix = "%")

# (a) composizione: natura del progetto e tipo di beneficiario
a <- read.csv("fig_2_13a_composizione.csv", encoding = "UTF-8")
tot_n <- tapply(a$n, a$natura_breve, sum)
a$quota <- a$n / tot_n[a$natura_breve]
a$benef <- factor(a$benef, levels = c("privato", "pubblico", "misto", "sconosciuto"),
                  labels = c("Privato", "Pubblico", "Misto", "Non ricavabile"))
a$etich <- paste0(gsub(" a ", "\na ", gsub(" ad ", "\nad ", a$natura_breve)), "\n(", num(tot_n[a$natura_breve]), ")")
priv <- unique(a[, c("natura_breve", "etich", "quota_con_privato")])

ga <- ggplot(a, aes(x = quota, y = etich, fill = benef)) +
  geom_col(width = 0.6, position = position_stack(reverse = TRUE)) +
  geom_text(aes(label = ifelse(quota >= 0.2, label_number(accuracy = 1, scale = 100, suffix = "%")(quota), ""),
                colour = benef == "Non ricavabile"),
            position = position_stack(vjust = 0.5, reverse = TRUE),
            family = font_tesi, size = 2.9, show.legend = FALSE) +
  scale_colour_manual(values = c("TRUE" = "#333333", "FALSE" = "white"), guide = "none") +
  geom_text(data = priv, aes(x = 1.03, y = etich,
                             label = paste0("con quota\nprivata: ", pc(100 * quota_con_privato))),
            inherit.aes = FALSE, hjust = 0, family = font_tesi, size = 2.8, colour = "#333333") +
  scale_fill_manual(values = c("Privato" = pal_tesi[["blu"]], "Pubblico" = pal_tesi[["verde"]],
                               "Misto" = pal_tesi[["ambra"]], "Non ricavabile" = pal_tesi[["grigio"]])) +
  scale_x_continuous(labels = function(x) paste0(round(100 * x), "%"), breaks = c(0, 0.5, 1),
                     expand = expansion(mult = c(0, 0))) +
  coord_cartesian(xlim = c(0, 1), clip = "off") +
  guides(fill = guide_legend(nrow = 2, byrow = TRUE)) +
  labs(x = "Progetti per tipo di beneficiario", y = NULL, tag = "(a)") +
  tema_tesi(base_size = 9.5) +
  theme(panel.grid.major.y = element_blank(), plot.margin = margin(8, 62, 8, 4),
        plot.tag = element_text(family = font_tesi, size = 10.5))

# (b) distribuzione di theta = ln(effettivo / previsto)
b <- read.csv("fig_2_13b_theta_ecdf.csv", encoding = "UTF-8")
b$gruppo <- factor(b$gruppo, levels = c("Senza quota privata", "Con quota privata"))
nb <- tapply(b$n, b$gruppo, max)
levels(b$gruppo) <- paste0(levels(b$gruppo), " (", num(nb[levels(b$gruppo)]), ")")
gb <- ggplot(b, aes(x = theta, y = quota, colour = gruppo)) +
  geom_vline(xintercept = 0, linetype = "dashed", linewidth = 0.4, colour = "#888888") +
  geom_vline(xintercept = -0.725, linetype = "dotted", linewidth = 0.5, colour = pal_tesi[["corallo"]]) +
  annotate("text", x = 0.06, y = 0.45, hjust = 0, family = font_tesi, size = 2.7, colour = "#555555",
           label = "effettivo\n= previsto") +
  annotate("text", x = -0.78, y = 0.97, hjust = 1, vjust = 1, family = font_tesi, size = 2.7,
           colour = pal_tesi[["corallo"]], label = "quota pubblica\n(mediana, in log)") +
  geom_step(linewidth = 0.9) +
  scale_colour_manual(values = setNames(c(pal_tesi[["blu"]], pal_tesi[["corallo"]]), levels(b$gruppo))) +
  guides(colour = guide_legend(nrow = 2)) +
  scale_x_continuous(labels = label_number(accuracy = 1, decimal.mark = ","), breaks = seq(-3, 0, 1)) +
  scale_y_continuous(labels = function(x) paste0(round(100 * x), "%"), breaks = seq(0, 1, 0.25)) +
  coord_cartesian(xlim = c(-3, 1.05), ylim = c(0, 1)) +
  labs(x = "θ = ln(effettivo / previsto), costo", y = "Progetti con θ ≤ x", tag = "(b)") +
  tema_tesi(base_size = 9.5) +
  theme(legend.position = "bottom", legend.key.width = unit(0.5, "cm"),
        plot.tag = element_text(family = font_tesi, size = 10.5), plot.margin = margin(8, 10, 8, 6))

png("fig_2_13_privati_cofinanziati.png", width = 13.5, height = 7.2, units = "cm", res = 600, bg = "white")
grid.newpage()
pushViewport(viewport(layout = grid.layout(1, 2, widths = unit(c(0.5, 0.5), "npc"))))
print(ga, vp = viewport(layout.pos.row = 1, layout.pos.col = 1))
print(gb, vp = viewport(layout.pos.row = 1, layout.pos.col = 2))
dev.off()
