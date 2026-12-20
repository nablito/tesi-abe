# =============================================================================
# Codifica del file: UTF-8
# Autore: Fabio Frasci
# 00_esegui_tutte_le_figure.R
# Rigenera in un solo passaggio tutte le figure della tesi prodotte in R,
# ciascuna con l'ingrandimento del testo usato in tesi (FIG_K).
# Aprire R con la cartella degli script come cartella di lavoro.
# Requisiti: R 4.2 o successivo; i pacchetti elencati sotto, installati qui
# se mancano. Le Figure 2.6 e 2.8 sono disegnate in Python (matplotlib):
# eseguire a parte fig_2_6_architettura.py e fig_2_8_griglia_audit.py.
# =============================================================================

# Gli script sono scritti in UTF-8 (lettere accentate nelle etichette)
if (!isTRUE(l10n_info()[["UTF-8"]])) {
  stop("Serve una sessione R in UTF-8: su Windows, R 4.2 o successivo.")
}

pacchetti <- c("ggplot2", "scales", "patchwork", "ggforce", "treemapify",
               "readr", "png", "systemfonts")
mancanti <- pacchetti[!vapply(pacchetti, requireNamespace, logical(1),
                              quietly = TRUE)]
if (length(mancanti) > 0) {
  message("Installo i pacchetti mancanti: ", paste(mancanti, collapse = ", "))
  install.packages(mancanti)
}

# Ingrandimento del testo usato in tesi per ciascuna figura (1 = nessuno)
fig_k <- c(fig_1_13_edimburgo = 1.1, fig_1_19_flessibilita_interpretabilita = 1.1,
           fig_2_7_apprendimento = 1.1, fig_2_9_copertura_fasi_lollipop = 1.1,
           fig_2_14_costo_previsto_raincloud = 1.1, fig_2_16_divisione_dati = 1.2,
           fig_3_1_cento_progetti = 1.1, fig_3_2_errore_entro_soglia = 1.1,
           fig_3_6_prior_grezza_robusta = 1.1, fig_3_7_stabilita_seed = 1.1,
           fig_3_9_verifiche_costo = 1.1, fig_3_11_copertura_intervalli = 1.1,
           fig_3_13_portafogli_casuali = 1.15)

# Script delle figure in ordine di capitolo e di numero
script <- list.files(pattern = "^fig_[0-9]+_[0-9]+_.*\\.R$")
cap <- as.integer(sub("^fig_([0-9]+)_.*$", "\\1", script))
num <- as.integer(sub("^fig_[0-9]+_([0-9]+)_.*$", "\\1", script))
script <- script[order(cap, num)]

for (s in script) {
  nome <- sub("\\.R$", "", s)
  k <- if (nome %in% names(fig_k)) fig_k[[nome]] else 1
  Sys.setenv(FIG_K = k)
  message("Eseguo ", s, if (k != 1) paste0(" (FIG_K = ", k, ")") else "")
  source(s, local = new.env(), encoding = "UTF-8")
  graphics.off()
}
Sys.setenv(FIG_K = 1)

message("Fatto: ", length(script), " script eseguiti; figure PNG (600 dpi) salvate in ",
        getwd())
