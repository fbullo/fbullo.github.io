# Python script of the textbook "Lectures on Neural Dynamics",
# by Francesco Bullo, https://fbullo.github.io/lnd

"""Phase portraits of two neurons with mutual inhibition and equal inputs: tau dx_i/dt = -x_i + relu(-w x_j + 1),
for w = 0.5 (one equilibrium), w = 1 (a segment of equilibria) and w = 2 (two stable equilibria and a saddle point).
Output: mutual-inhibition-phasep.pdf, written beside this script."""
import os
import numpy as np
import matplotlib.pyplot as plt

plt.rcParams.update({"text.usetex": True, "font.family": "serif", "font.serif": ["Computer Modern Roman"],
                     "text.latex.preamble": r"\usepackage{amsmath,amssymb,amsfonts}",
                     "font.size": 10, "axes.labelsize": 10, "xtick.labelsize": 9, "ytick.labelsize": 9})
LIGHTBLUE, ORANGE = "#0085ff", "#d35000"
OUTDIR = os.path.dirname(os.path.abspath(__file__))
relu, HI = lambda y: np.maximum(y, 0.0), 1.3

fig, axes = plt.subplots(1, 3, figsize=(6.6, 2.35))
for ax, w, stable, unstable in ((axes[0], 0.5, [(2/3, 2/3)], []), (axes[1], 1.0, [], []), (axes[2], 2.0, [(1, 0), (0, 1)], [(1/3, 1/3)])):
    g = np.linspace(0, HI, 80); X1, X2 = np.meshgrid(g, g)
    ax.streamplot(X1, X2, -X1 + relu(-w*X2 + 1), -X2 + relu(-w*X1 + 1), density=0.85, color=LIGHTBLUE, linewidth=0.6, arrowsize=0.7, zorder=1)
    if w == 1: ax.plot([0, 1], [1, 0], color=ORANGE, linewidth=2.6, zorder=3, clip_on=False)
    for p in stable: ax.plot(*p, "o", color=ORANGE, markersize=5.5, zorder=5, clip_on=False)
    for p in unstable: ax.plot(*p, "o", color="white", markeredgecolor=ORANGE, markeredgewidth=1.4, markersize=5.5, zorder=5)
    ax.set_xlim(0, HI); ax.set_ylim(0, HI); ax.set_aspect("equal", "box"); ax.set_xticks([0, 0.5, 1]); ax.set_yticks([0, 0.5, 1])
    ax.set_xlabel(r"$x_1$", labelpad=1); ax.set_ylabel(r"$x_2$", labelpad=2); ax.set_title(rf"$w={w:g}$", fontsize=10)
    for s in ("top", "right"): ax.spines[s].set_visible(False)
fig.tight_layout(pad=0.3, w_pad=1.2)
fig.savefig(os.path.join(OUTDIR, "mutual-inhibition-phasep.pdf"))
