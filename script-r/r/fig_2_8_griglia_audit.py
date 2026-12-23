# Autore: Fabio Frasci
# Figura 2.8 – La griglia dell'audit: i controlli sul dato per categoria di qualità.
# Schema (nessun dato): categorie di Wang e Strong (1996, p. 20) e controlli del par. 2.2.
import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
from matplotlib.patches import FancyBboxPatch
from matplotlib.font_manager import FontProperties, fontManager

# Carattere: Liberation Serif o, se manca (Windows), Times New Roman, che ha le stesse metriche
PRESENTI = {f.name for f in fontManager.ttflist}
SERIF = next((c for c in ("Liberation Serif", "Times New Roman") if c in PRESENTI), "serif")
F_REG, F_BOLD, F_IT = (FontProperties(family=SERIF), FontProperties(family=SERIF, weight="bold"),
                       FontProperties(family=SERIF, style="italic"))
BLU, VERDE, AMBRA, CORALLO = "#1F3A5F", "#2A9D8F", "#E9B44C", "#E76F51"


def tinta(hex_colore, a=0.12):
    r, g, b = (int(hex_colore[i:i + 2], 16) / 255 for i in (1, 3, 5))
    return (1 - a + a * r, 1 - a + a * g, 1 - a + a * b)


CATEGORIE = [
    ("Intrinseca", "il dato è corretto in sé", CORALLO, [
        ("Coerenza temporale", "12.130 righe scartate: la fine precede l’inizio"),
        ("Valori anomali", "48 e 2.512 righe, tenute e trattate a parte"),
    ]),
    ("Contestuale", "il dato è adatto al compito", VERDE, [
        ("Livello di analisi", "il progetto intero, come in Nablito PMC™"),
        ("Costo effettivo", "i pagamenti ai beneficiari"),
        ("Investimenti privati", "solo quelli cofinanziati da fondi pubblici"),
        ("Progetti in corso", "8,7%, pagamenti fino al 95%"),
        ("Valore previsto", "il finanziamento, che fa da tetto ai pagamenti"),
    ]),
    ("Rappresentazionale", "il dato è interpretabile", BLU, [
        ("Metadati", "descrizioni scambiate in otto fasi, si usano i nomi dei campi"),
        ("Definizioni", "quelle ufficiali dei campi usati (Tabella C.1)"),
    ]),
    ("Accessibilità", "il dato è accessibile", AMBRA, [
        ("Dati aperti", "licenza CC BY 4.0, formato CSV, aggiornamento bimestrale"),
        ("Versione", "dati al 30/04/2026"),
    ]),
]

W_CM, RIGA, GAP, PAD = 13.5, 0.46, 0.22, 0.16          # altezze in cm
K, KV = 1.15, 1.12                                     # testo più grande: categorie +15%, voci +12% (oltre non entrano)
H_CM = sum(len(c[3]) * RIGA + 2 * PAD for c in CATEGORIE) + GAP * (len(CATEGORIE) - 1)
fig = plt.figure(figsize=(W_CM / 2.54, H_CM / 2.54), dpi=600)
ax = fig.add_axes([0, 0, 1, 1])
ax.set_xlim(0, W_CM)
ax.set_ylim(0, H_CM)
ax.axis("off")

X_ETI, W_ETI = 0.05, 3.55
X_VOCI = X_ETI + W_ETI + 0.15
y = H_CM
for nome, definizione, colore, voci in CATEGORIE:
    h = len(voci) * RIGA + 2 * PAD
    y0 = y - h
    ax.add_patch(FancyBboxPatch((X_ETI, y0 + 0.02), W_ETI, h - 0.04, boxstyle="round,pad=0,rounding_size=0.12",
                                fc=colore, ec="none"))
    colore_testo = "#000000" if colore == AMBRA else "white"
    ax.text(X_ETI + 0.2, y0 + h / 2 + 0.13, nome, fontproperties=F_BOLD, fontsize=9.5 * K,
            color=colore_testo, va="center", ha="left")
    ax.text(X_ETI + 0.2, y0 + h / 2 - 0.2, definizione, fontproperties=F_IT, fontsize=7.6 * K,
            color=colore_testo, va="center", ha="left")
    ax.add_patch(FancyBboxPatch((X_VOCI, y0 + 0.02), W_CM - X_VOCI - 0.05, h - 0.04,
                                boxstyle="round,pad=0,rounding_size=0.12", fc=tinta(colore), ec=colore, lw=0.6))
    for k, (titolo, esito) in enumerate(voci):
        yy = y - PAD - (k + 0.5) * RIGA
        t = ax.text(X_VOCI + 0.2, yy, titolo + ": ", fontproperties=F_BOLD, fontsize=8 * KV, color="#000000",
                    va="center", ha="left")
        fig.canvas.draw()
        bb = t.get_window_extent().transformed(ax.transData.inverted())
        ax.text(bb.x1, yy, esito, fontproperties=F_REG, fontsize=8 * KV, color="#000000", va="center", ha="left")
    y = y0 - GAP

# controllo: ogni testo resta dentro il suo riquadro
fig.canvas.draw()
for t in ax.texts:
    bb = t.get_window_extent().transformed(ax.transData.inverted())
    print(round(bb.x0, 2), round(bb.x1, 2), t.get_text()[:40])
fig.savefig("fig_2_8_griglia_audit.png", dpi=600, facecolor="white")
plt.close(fig)
