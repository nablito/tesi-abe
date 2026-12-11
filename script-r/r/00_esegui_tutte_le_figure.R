# =============================================================================
# Codifica del file: UTF-8
# 00_esegui_tutte_le_figure.R
# Rigenera in un solo passaggio le 12 figure del capitolo 1.
# Aprire prima il progetto Frasci_script_R_capitolo_1.Rproj: RStudio imposta
# così come cartella di lavoro quella che contiene gli script.
# Requisiti: R 4.2 o successivo; ggplot2 (3.4 o successivo) e scales,
# installati qui se mancano
# =============================================================================

# Gli script sono scritti in UTF-8 (lettere accentate nelle etichette)
if (!isTRUE(l10n_info()[["UTF-8"]])) {
  stop("Serve una sessione R in UTF-8: su Windows, R 4.2 o successivo.")
}

pacchetti <- c("ggplot2", "scales")
mancanti <- pacchetti[!vapply(pacchetti, requireNamespace, logical(1),
                              quietly = TRUE)]
if (length(mancanti) > 0) {
  message("Installo i pacchetti mancanti: ", paste(mancanti, collapse = ", "))
  install.packages(mancanti)
}

# Script delle figure in ordine di numero (1.1, 1.2, ..., 1.12)
script <- list.files(pattern = "^fig_1_[0-9]+_.*\\.R$")
numero <- as.integer(sub("^fig_1_([0-9]+)_.*$", "\\1", script))
script <- script[order(numero)]

for (s in script) {
  message("Eseguo ", s)
  source(s, local = new.env(), encoding = "UTF-8")
}

message("Fatto: ", length(script), " figure PNG (600 dpi) salvate in ",
        getwd())
