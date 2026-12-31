# Python script of the textbook "Lectures on Neural Dynamics",
# by Francesco Bullo, https://fbullo.github.io/lnd

"""Regimes of the E-I pair in the plane of wEI wIE/(1 + wII) and wEE, for wII and the time constants estimated by
Sanzeni et al. (2020) in the visual cortex of the mouse.  The dot marks their estimate of the weights.
Output: EI-pair-regimes.pdf, written beside this script."""
import os
import numpy as np
import matplotlib.pyplot as plt

plt.rcParams.update({"text.usetex": True, "font.family": "serif", "font.serif": ["Computer Modern Roman"],
                     "text.latex.preamble": r"\usepackage{amsmath,amssymb,amsfonts}",
                     "font.size": 10, "axes.labelsize": 10, "xtick.labelsize": 9, "ytick.labelsize": 9})
BLUE, LIGHTBLUE, ORANGE, GRAY, LIGHTGRAY = "#006CD4", "#58b1ff", "#d35000", "#4d4d4d", "#8c8c8c"
OUTDIR = os.path.dirname(os.path.abspath(__file__))

wII, tauE, tauI = 7.11, 7.8, 34.3
trace = 1 + tauE/tauI*(1 + wII)                # second condition: wEE < trace
A = np.linspace(0, 4, 401); HI = 4.0
fig, ax = plt.subplots(figsize=(3.6, 3.1))
ax.fill_between(A, np.minimum(1 + A, trace), HI, color="#e6e6e6", linewidth=0)
ax.fill_between(A, 1, np.minimum(1 + A, trace), color="#ffd9bf", linewidth=0)
ax.fill_between(A, 0, 1, color="#cfe6ff", linewidth=0)
ax.fill_between(A, 0, np.maximum(1 - A, 0), color="#8cc8ff", linewidth=0)
k = A <= trace - 1
ax.plot(A[k], 1 + A[k], color=GRAY, linewidth=1.2); ax.plot([trace - 1, 4], [trace, trace], color=GRAY, linewidth=1.2)
ax.plot([0, 4], [1, 1], color=GRAY, linewidth=1.2); ax.plot([0, 1], [1, 0], color=GRAY, linewidth=1.0, linestyle="--")
g, wEE = 1.77*8.54/(1 + wII), 2.56
ax.plot(g, wEE, "o", color="black", markersize=5)
print("mouse", g, wEE, "trace bound", trace)
ax.text(2.35, 3.4, "unstable", ha="center", va="center"); ax.text(2.75, 1.85, "inhibition-stabilized", ha="center", va="center")
ax.text(2.5, 0.5, "globally stable", ha="center", va="center")
ax.set_xlim(0, 4); ax.set_ylim(0, HI); ax.set_xticks(range(5)); ax.set_yticks(range(5))
ax.set_xlabel(r"$w_{\textup{EI}}w_{\textup{IE}}/(1+w_{\textup{II}})$"); ax.set_ylabel(r"$w_{\textup{EE}}$")
fig.tight_layout(pad=0.3, w_pad=1.2)
fig.savefig(os.path.join(OUTDIR, "EI-pair-regimes.pdf"))
