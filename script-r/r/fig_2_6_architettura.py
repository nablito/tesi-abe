# =============================================================================
# Codifica del file: UTF-8
# Autore: Fabio Frasci
# fig_2_6_architettura.py
# Figura 2.6 – L'architettura di Nablito PMC e l'innesto predisposto per ABE.
# Schema disegnato con matplotlib, carattere Liberation Serif, 600 dpi.
# Dimensioni: 13,5 x 10,59 cm (larghezza della colonna di testo).
# Coordinate in centimetri, origine in alto a sinistra.
# =============================================================================

import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
from matplotlib.font_manager import fontManager
from matplotlib.patches import FancyBboxPatch, FancyArrowPatch

L, H = 13.5, 10.59                       # larghezza e altezza in cm
K = 1.1                                  # testo più grande del 10% rispetto alla versione precedente
PT_TIT, PT_H, PT_B = 10.65 * K, 9.6 * K, 8.7 * K
PASSO = 0.375                            # interlinea del testo, in cm

NAVY, TEAL, CORAL, AMBRA = "#1F3A5F", "#2A9D8F", "#E76F51", "#D9A03A"
GRIGIO, TESTO = "#6E7681", "#000000"
# Carattere: Liberation Serif o, se manca (Windows), Times New Roman, che ha le stesse metriche
PRESENTI = {f.name for f in fontManager.ttflist}
SERIF = next((c for c in ("Liberation Serif", "Times New Roman") if c in PRESENTI), "serif")
plt.rcParams["font.family"] = SERIF

fig = plt.figure(figsize=(L / 2.54, H / 2.54), dpi=600)
ax = fig.add_axes([0, 0, 1, 1])
ax.set_xlim(0, L); ax.set_ylim(H, 0); ax.axis("off")
R = fig.canvas.get_renderer()


def scatola(x0, y0, x1, y1, bordo, fondo, lw=1.6, r=0.16, z=1):
    ax.add_patch(FancyBboxPatch((x0, y0), x1 - x0, y1 - y0, boxstyle=f"round,pad=0,rounding_size={r}",
                                linewidth=lw, edgecolor=bordo, facecolor=fondo, zorder=z))


def testo(x, y, s, size=PT_B, colore=TESTO, peso="normal", stile="normal", ha="left", z=5):
    return ax.text(x, y, s, fontsize=size, color=colore, fontweight=peso, fontstyle=stile,
                   ha=ha, va="center", zorder=z)


def titolo(x, y, s, extra=None):
    """Titolo in grassetto seguito, se c'è, da una parte in corsivo grigio."""
    t = testo(x, y, s, size=PT_H, peso="bold")
    if extra:
        bb = t.get_window_extent(R).transformed(ax.transData.inverted())
        testo(bb.x1 + 0.17, y, extra, size=PT_H, colore=TESTO, stile="italic")


def righe(x, y0, lista, **kw):
    for i, s in enumerate(lista):
        testo(x, y0 + i * PASSO, s, **kw)


def freccia(p0, p1, colore=NAVY, lw=1.5, stile="-|>", tratt=None, z=6):
    a = FancyArrowPatch(p0, p1, arrowstyle=stile, mutation_scale=9, linewidth=lw, color=colore,
                        shrinkA=0, shrinkB=0, zorder=z)
    if tratt:
        a.set_linestyle(tratt)
    ax.add_patch(a)


# --- Nablito PMC ------------------------------------------------------------------
scatola(0.08, 0.07, 9.04, 10.53, NAVY, "white", lw=1.9, r=0.2)
ax.add_patch(FancyBboxPatch((0.08, 0.07), 8.96, 0.82, boxstyle="round,pad=0,rounding_size=0.2",
                            linewidth=1.9, edgecolor=NAVY, facecolor=NAVY, zorder=2))
ax.add_patch(plt.Rectangle((0.08, 0.6), 8.96, 0.29, facecolor=NAVY, edgecolor=NAVY, linewidth=1.9, zorder=2))
testo(4.56, 0.47, "Nablito PMC™ 1.0.5", size=PT_TIT, colore="white", peso="bold", ha="center")

# Interfaccia
scatola(0.35, 1.00, 8.75, 2.43, GRIGIO, "#F1F2F4")
titolo(0.60, 1.36, "Interfaccia", "(ui/)")
righe(0.60, 1.77, ["sette schede: Dashboard, Previsioni, Rischi,",
                   "Scenari, Decisioni, Avanzamento, Lezioni"])

# Dati
scatola(0.35, 2.93, 8.75, 3.89, AMBRA, "#FDF5E3")
titolo(0.60, 3.40, "Dati", "(data/)")
righe(3.95, 3.22, ["un database SQLite", "per ogni progetto"])

# Calcolo
scatola(0.35, 4.47, 8.75, 10.31, NAVY, "#EAF0F7")
titolo(0.60, 4.79, "Calcolo", "(core/)")

# Strato di stima
scatola(0.56, 5.49, 4.95, 9.33, NAVY, "white")
titolo(0.79, 5.81, "Strato di stima")
testo(0.79, 6.19, "estimation.py", colore=TESTO, stile="italic")
testo(0.79, 6.64, "three_point()", stile="italic")
righe(0.79, 7.03, ["stima a tre punti → PERT,", "triangolare o log-normale"])
scatola(0.70, 7.75, 4.80, 9.19, CORAL, "#FCEDE8", z=2)
testo(0.89, 8.07, "from_mean_stddev()", colore=CORAL, stile="italic")
righe(0.89, 8.46, ["porta d’ingresso per", "stime corrette"])

# Simulatori
scatola(5.35, 5.49, 8.70, 7.60, NAVY, "white")
titolo(5.57, 5.81, "Simulatori")
righe(5.57, 6.18, ["monte_carlo.py,", "schedule.py"], colore=TESTO, stile="italic")
righe(5.57, 6.95, ["Monte Carlo e", "percorso critico"])

# Altri motori
scatola(5.35, 8.50, 8.70, 10.18, GRIGIO, "white")
titolo(5.57, 8.76, "Altri motori")
righe(5.57, 9.13, ["EVM, AHP, rischi,", "scenari, lezioni,", "verifica di coerenza"])

# frecce interne
freccia((3.65, 2.43), (3.65, 5.49))                     # stime a tre punti
freccia((7.45, 5.49), (7.45, 2.43))                     # risultati
freccia((4.95, 6.58), (5.35, 6.58))                     # strato di stima -> simulatori
testo(3.50, 2.68, "stime a tre punti", colore=NAVY, stile="italic", ha="right")
testo(7.61, 2.68, "risultati", colore=NAVY, stile="italic")

# --- Progetti conclusi e Modello ABE -----------------------------------------------
scatola(9.40, 0.07, 13.43, 1.77, GRIGIO, "#F1F2F4")
testo(11.42, 0.39, "Progetti conclusi", size=PT_H, peso="bold", ha="center")
righe(11.42, 0.77, ["OpenCoesione:", "piano e consuntivo"], ha="center")
testo(11.42, 0.77 + 2 * PASSO, "(parr. 2.2 e 2.3)", colore=TESTO, stile="italic", ha="center")
freccia((11.42, 1.77), (11.42, 2.22), colore=TEAL)

scatola(9.40, 2.22, 13.43, 6.40, TEAL, "#E8F5F3")
testo(11.42, 2.58, "Modello ABE", size=PT_H * 1.055, colore=TEAL, peso="bold", ha="center")
testo(11.42, 2.99, "progetto separato", colore=TESTO, stile="italic", ha="center")
righe(11.42, 3.52, ["impara dai progetti", "della stessa classe", "quanto correggere", "la stima"], ha="center")
righe(11.42, 5.24, ["restituisce media e", "deviazione standard", "corrette (par. 2.4)"], ha="center")

# innesto predisposto (tratteggiato)
ax.plot([10.01, 10.01, 4.95], [6.40, 8.26, 8.26], color=CORAL, linewidth=1.6,
        linestyle=(0, (4, 2.5)), zorder=6, solid_capstyle="butt")
freccia((4.96, 8.26), (4.81, 8.26), colore=CORAL, lw=1.6)
testo(10.25, 6.92, "innesto predisposto", colore=CORAL, peso="bold")
testo(10.25, 7.30, "(sviluppo dopo la tesi)", colore=CORAL, stile="italic")

fig.savefig("fig_2_6_architettura.png", dpi=600, facecolor="white")
plt.close(fig)
