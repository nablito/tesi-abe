# Autore: Fabio Frasci
# Crea le immagini del sito della tesi: il QR code (PNG e SVG) e l'anteprima che compare quando si condivide il link.
# Uso: aprire il file in RStudio dalla cartella del sito e premere Source. Serve solo R, senza pacchetti.
# Il QR code porta a https://nablito.github.io/tesi-abe/ ed è lo stesso già stampato nella tesi, modulo per modulo.

stopifnot(file.exists("index.html"), dir.exists("abe"))   # va eseguito dalla cartella del sito
dir.create("qr", showWarnings = FALSE)

## 1. QR code ------------------------------------------------------------------
moduli <- c(
  "111111101011010110111111001111111",
  "100000100010011000101100001000001",
  "101110100100011000001110101011101",
  "101110100110011000100101101011101",
  "101110101111001110001110001011101",
  "100000101011011101110111101000001",
  "111111101010101010101010101111111",
  "000000000000001010111101000000000",
  "011111110110111001111011100110001",
  "001110011000110011111001001101101",
  "010010110000110011000010111010100",
  "011101011111100111100000010011111",
  "000011110101101010011111110111011",
  "100110001001100100100000101101011",
  "001000100100101001001010011001010",
  "110011000001010010000111011111100",
  "010111111110011001100001110111001",
  "100110010110000100111101001101101",
  "110010111110000100000100100110110",
  "010111001111101100101111110111110",
  "000001110101001111000100110111001",
  "100101001010000010001011101001101",
  "100100110100001000110010011010110",
  "101010001001000111011100001101111",
  "100111100010011000011010111110000",
  "000000001011100010011000100010101",
  "111111101111000000101011101010110",
  "100000101100001010000001100011101",
  "101110101011100000111110111111011",
  "101110101011111110100101110011101",
  "101110101110011010101010101101100",
  "100000101011100000000110000011100",
  "111111100001000100100011101101010")
m <- do.call(rbind, lapply(strsplit(moduli, ""), as.integer))
q <- matrix(0L, 41, 41); q[5:37, 5:37] <- m                # margine bianco di 4 moduli
png("qr/qr_tesi_abe.png", width = 1640, height = 1640, res = 300)
par(mar = rep(0, 4), xaxs = "i", yaxs = "i"); plot.new(); plot.window(c(0, 1), c(0, 1))
rasterImage(as.raster(1 - q), 0, 0, 1, 1, interpolate = FALSE)
invisible(dev.off())

k <- which(t(q) == 1L, arr.ind = TRUE); x <- k[, 1] - 1; y <- k[, 2] - 1
cat('<?xml version="1.0" encoding="UTF-8"?>\n',
    '<svg width="41mm" height="41mm" version="1.1" viewBox="0 0 41 41" xmlns="http://www.w3.org/2000/svg">',
    '<title>QR code della tesi di Fabio Frasci</title><rect width="41" height="41" fill="#ffffff"/><path d="',
    paste0("M", x, ",", y, "h1v1h-1z", collapse = ""), '" fill="#000000"/></svg>\n',
    sep = "", file = "qr/qr_tesi_abe.svg")

## 2. Anteprima del link -------------------------------------------------------
png("anteprima.png", width = 1200, height = 630, res = 72)
par(mar = rep(0, 4), xaxs = "i", yaxs = "i", family = "sans"); plot.new(); plot.window(c(0, 1200), c(0, 630))
rect(0, 0, 1200, 630, col = "#1F3A5F", border = NA)
testo <- function(y, s, px, col = "white", font = 1) text(80, y, s, adj = c(0, 0.5), cex = px / 12, col = col, font = font)
testo(520, "Modello ABE", 40, "#8fb4e0", 2)
testo(435, "Quanto puoi fidarti", 78, font = 2)
testo(345, "del tuo piano?", 78, font = 2)
tondo <- function(x0, x1, y, h, col) {                      # barra con le estremità tonde
  a <- seq(pi / 2, 3 * pi / 2, length.out = 60); r <- h / 2
  polygon(c(x0 + r + r * cos(a), x1 - r - r * cos(a)), c(y + r * sin(a), y - r * sin(a)), col = col, border = NA)
}
tondo(80, 1120, 225, 34, "#4f7db3"); tondo(300, 760, 225, 34, "#cfe0f3")
rect(432, 188, 444, 262, col = "white", border = "#1F3A5F", lwd = 4)
symbols(560, 225, circles = 21, inches = FALSE, add = TRUE, bg = "#E8742A", fg = "white", lwd = 4)
testo(120, "Tesi di laurea magistrale di Fabio Frasci", 34, font = 2)
testo(72, "Universitas Mercatorum", 30, "#cfe0f3")
invisible(dev.off())
cat("Fatto: qr/qr_tesi_abe.png, qr/qr_tesi_abe.svg, anteprima.png\n")
