# Python script of the textbook "Lectures on Neural Dynamics",
# by Francesco Bullo, https://fbullo.github.io/lnd

"""Well-posedness of the implicit layer z = Phi(W z + u) with two hidden units and W = [[0, w12], [w21, 0]].
Regions of the plane (w12, w21) in which three sufficient conditions hold: (i) the spectral radius of |W| is
less than 1, that is, |w12 w21| < 1; (ii) the symmetric part of I - W is positive definite, that is,
|w12 + w21| < 2; (iii) W - I is Hurwitz diagonally stable, that is, w12 w21 < 1.  In the gray region the matrix
I - W is not a P-matrix.  The dot marks the matrix with w12 = 4 and w21 = -1.
Output: implicit-wellposed-regions.pdf, written beside this script."""
import os
import numpy as np
import matplotlib.pyplot as plt
from matplotlib.patches import Patch

plt.rcParams.update({"text.usetex": True, "font.family": "serif", "font.serif": ["Computer Modern Roman"],
                     "text.latex.preamble": r"\usepackage{amsmath,amssymb,amsfonts}",
                     "font.size": 10, "axes.labelsize": 10, "xtick.labelsize": 9, "ytick.labelsize": 9,
                     "hatch.linewidth": 0.7})
BLUE, LIGHTBLUE, ORANGE, GRAY, LIGHTGRAY = "#006CD4", "#58b1ff", "#d35000", "#4d4d4d", "#8c8c8c"
OUTDIR = os.path.dirname(os.path.abspath(__file__))

L = 5.0
a = np.linspace(-L, L, 1001); A, B = np.meshgrid(a, a)
fig, ax = plt.subplots(figsize=(3.6, 3.4))
ax.contourf(A, B, A*B, levels=[-1e9, -1, 1, 1e9], colors=["#cfe6ff", "#8cc8ff", "#e6e6e6"])
ax.fill_between(a, -a - 2, -a + 2, facecolor="none", edgecolor=ORANGE, hatch="////", linewidth=0)
for s in (-2, 2):
    ax.plot(a, -a + s, color=ORANGE, linewidth=1.0)
for sign in (1, -1):
    for branch in (a[a > 0.01], a[a < -0.01]):
        ax.plot(branch, sign/branch, color=GRAY, linewidth=1.2 if sign == 1 else 0.9, linestyle="-" if sign == 1 else "--")
ax.plot(4, -1, "o", color="black", markersize=5)
ax.set_xlim(-L, L); ax.set_ylim(-L, L); ax.set_xticks(range(-4, 5, 2)); ax.set_yticks(range(-4, 5, 2))
ax.set_xlabel(r"$w_{12}$"); ax.set_ylabel(r"$w_{21}$", labelpad=1); ax.set_aspect("equal")
handles = [Patch(facecolor="#8cc8ff", edgecolor=GRAY, linewidth=0.5, label="(i)"),
           Patch(facecolor="white", edgecolor=ORANGE, hatch="////", linewidth=0.5, label="(ii)"),
           Patch(facecolor="#cfe6ff", edgecolor=GRAY, linewidth=0.5, label="(iii)"),
           Patch(facecolor="#e6e6e6", edgecolor=GRAY, linewidth=0.5, label="none")]
ax.legend(handles=handles, loc="upper right", fontsize=9, framealpha=1, edgecolor=LIGHTGRAY, handlelength=1.4,
          borderpad=0.4, labelspacing=0.3)
fig.tight_layout(pad=0.3)
fig.savefig(os.path.join(OUTDIR, "implicit-wellposed-regions.pdf"))
