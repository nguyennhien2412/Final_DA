"""Shared figure standard for every Python figure in the project.

Journal-style rules applied (course slides: Week 9 Academic Visualisation, Lab 9, Session 3):
  * drawn at final print size: 89 mm (one column) or 183 mm (two columns), height <= 170 mm
  * Arial/Helvetica (Liberation Sans is the metric-compatible fallback), 5-7 pt text
  * vector PDF with embedded TrueType fonts (+ 600 dpi PNG for slides)
  * colour-blind-safe Okabe-Ito colours; one object = one colour across the whole project
  * no titles or source lines inside the figure: the caption carries the finding, n and source
  * panel labels a, b, c in bold lower case
  * every figure writes the values it plots to tables/<name>_values.csv
"""
from pathlib import Path
import matplotlib as mpl
import matplotlib.pyplot as plt

MM = 1 / 25.4
COL1, COL2 = 89, 183                       # mm

# Okabe-Ito palette
OI = {"black": "#000000", "orange": "#E69F00", "sky": "#56B4E9", "green": "#009E73",
      "yellow": "#F0E442", "blue": "#0072B2", "vermillion": "#D55E00", "purple": "#CC79A7"}
# fixed meanings (used identically in the R figures)
F1_COL, F2_COL = OI["blue"], OI["vermillion"]               # factor 1 code production, factor 2 context & communication
LIKERT_COLS = [OI["orange"], "#BBBBBB", "#A9D7F5", OI["sky"]]  # not useful | no strong opinion | useful | very useful
GREY_LIGHT, GREY_MID, GREY_DARK = "#D9D9D9", "#999999", "#4D4D4D"
TEXT, TEXT2, GRID = "#000000", "#555555", "#E5E5E5"
SEQ_CMAP = "Blues"                                        # one-hue sequential scale for correlations

mpl.rcParams.update({
    "font.family": "sans-serif",
    "font.sans-serif": ["Arial", "Liberation Sans", "Helvetica", "DejaVu Sans"],
    "font.size": 6.5, "axes.titlesize": 6.5, "axes.labelsize": 6.5,
    "xtick.labelsize": 6, "ytick.labelsize": 6, "legend.fontsize": 6,
    "axes.linewidth": 0.5, "xtick.major.width": 0.5, "ytick.major.width": 0.5,
    "xtick.major.size": 2.5, "ytick.major.size": 2.5, "lines.linewidth": 0.8,
    "axes.edgecolor": TEXT2, "axes.labelcolor": TEXT, "xtick.color": TEXT, "ytick.color": TEXT,
    "axes.spines.top": False, "axes.spines.right": False, "legend.frameon": False,
    "pdf.fonttype": 42, "ps.fonttype": 42, "svg.fonttype": "none",
    "savefig.dpi": 600, "savefig.bbox": "standard", "figure.dpi": 150,
})


def figure_mm(w_mm, h_mm, **kw):
    """Create a figure at its final printed size (millimetres)."""
    kw.setdefault("layout", "constrained")
    return plt.subplots(figsize=(w_mm * MM, h_mm * MM), **kw)


def panel_label(ax, letter, x=-0.02, y=1.02):
    ax.text(x, y, letter, transform=ax.transAxes, fontsize=8, fontweight="bold", ha="right", va="bottom")


def save(fig, name, values=None, root=None):
    """Save figures/<name>.pdf + .png at final size and tables/<name>_values.csv."""
    root = Path(root) if root else Path(__file__).resolve().parents[1]
    (root / "figures").mkdir(exist_ok=True); (root / "tables").mkdir(exist_ok=True)
    fig.savefig(root / "figures" / f"{name}.pdf")
    fig.savefig(root / "figures" / f"{name}.png")
    if values is not None:
        values.to_csv(root / "tables" / f"{name}_values.csv", index=False)
