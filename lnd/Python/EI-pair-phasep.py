# Python script of the textbook "Lectures on Neural Dynamics",
# by Francesco Bullo, https://fbullo.github.io/lnd

"""Phase portraits of an excitatory and an inhibitory neuron with rectified linear units and unit dissipation.
Left: wEE = wEI = wIE = 2, wII = 1, u = (2, 0).  Center: the same weights with u = (2, 0.5).
Right: no inhibition of the excitatory neuron, wEI = 0, with u = (2, 0): the excitatory activity diverges.
Curves along which one of the two activities is stationary: orange for the excitatory neuron, blue for the inhibitory neuron.
Output: EI-pair-phasep.pdf, written beside this script."""
import os
import numpy as np
import matplotlib.pyplot as plt

plt.rcParams.update({"text.usetex": True, "font.family": "serif", "font.serif": ["Computer Modern Roman"],
                     "text.latex.preamble": r"\usepackage{amsmath,amssymb,amsfonts}",
                     "font.size": 10, "axes.labelsize": 10, "xtick.labelsize": 9, "ytick.labelsize": 9})
BLUE, ORANGE, GRAY, LIGHTGRAY = "#006CD4", "#d35000", "#4d4d4d", "#8c8c8c"
OUTDIR = os.path.dirname(os.path.abspath(__file__))
relu, HI, wEE, wIE, wII = lambda y: np.maximum(y, 0.0), 4.0, 2.0, 2.0, 1.0

fig, axes = plt.subplots(1, 3, figsize=(6.6, 2.4))
for ax, wEI, uI, title in ((axes[0], 2.0, 0.0, r"$u=(2,0)$"), (axes[1], 2.0, 0.5, r"$u=(2,0.5)$"),
                           (axes[2], 0.0, 0.0, r"$u=(2,0)$ and $w_{\textup{EI}}=0$")):
    g = np.linspace(0, HI, 201); E, I = np.meshgrid(g, g)
    fE, fI = -E + relu(wEE*E - wEI*I + 2.0), -I + relu(wIE*E - wII*I + uI)
    ax.streamplot(E, I, fE, fI, density=0.85, color=LIGHTGRAY, linewidth=0.6, arrowsize=0.7, zorder=1)
    if wEI > 0: ax.plot(g, (wEE - 1)/wEI*g + 1.0, color=ORANGE, linewidth=1.5, zorder=3)       # dxE/dt = 0
    ax.plot(g, relu(wIE*g + uI)/(1 + wII), color=BLUE, linewidth=1.5, zorder=3)                 # dxI/dt = 0
    if wEI > 0:
        x = np.linalg.solve([[1 - wEE, wEI], [-wIE, 1 + wII]], [2.0, uI]); print(title, x)
        ax.plot(*x, "o", color="black", markersize=5.5, zorder=5)
        if uI > 0: ax.plot(2, 2, "o", color="white", markeredgecolor=GRAY, markersize=5, zorder=4)
    ax.set_xlim(0, HI); ax.set_ylim(0, HI); ax.set_aspect("equal", "box"); ax.set_xticks([0, 2, 4]); ax.set_yticks([0, 2, 4])
    ax.set_xlabel(r"$x_{\textup{E}}$", labelpad=1); ax.set_ylabel(r"$x_{\textup{I}}$", labelpad=2); ax.set_title(title, fontsize=10)
    for s in ("top", "right"): ax.spines[s].set_visible(False)
fig.tight_layout(pad=0.3, w_pad=1.2)
fig.savefig(os.path.join(OUTDIR, "EI-pair-phasep.pdf"))
