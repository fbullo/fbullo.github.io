# Python script of the textbook "Lectures on Neural Dynamics",
# by Francesco Bullo, https://fbullo.github.io/lnd

"""Two neurons that inhibit each other with weight w: tau dx_i/dt = -x_i + relu(-w x_j + u_i), with inputs u = (1, 0.8).
Left: w = 0.5, both neurons remain active.  Right: w = 2, winner-take-all behavior with two stable equilibria.
Output: lateral-inhibition-phasep.pdf, written beside this script."""
import os
import numpy as np
import matplotlib.pyplot as plt

plt.rcParams.update({"text.usetex": True, "font.family": "serif", "font.serif": ["Computer Modern Roman"],
                     "text.latex.preamble": r"\usepackage{amsmath,amssymb,amsfonts}",
                     "font.size": 10, "axes.labelsize": 10, "xtick.labelsize": 9, "ytick.labelsize": 9})
DARKBLUE, LIGHTBLUE, ORANGE, GRAY = "#002447", "#0085ff", "#d35000", "#4d4d4d"
OUTDIR = os.path.dirname(os.path.abspath(__file__))
relu, u, HI = lambda y: np.maximum(y, 0.0), (1.0, 0.8), 1.3

def panel(ax, w, stable, unstable, title):
    g = np.linspace(0, HI, 80); X1, X2 = np.meshgrid(g, g)
    ax.streamplot(X1, X2, -X1 + relu(-w*X2 + u[0]), -X2 + relu(-w*X1 + u[1]), density=0.9, color=LIGHTBLUE,
                  linewidth=0.6, arrowsize=0.7, zorder=1)
    x = np.zeros(2); path = [x]                                               # solution from the origin
    for _ in range(3000):
        x = x + 0.01*(-x + relu(-w*x[::-1] + np.array(u))); path.append(x)
    ax.plot(*np.array(path).T, color=DARKBLUE, linewidth=1.8, zorder=3)
    ax.plot(0, 0, "o", color="white", markeredgecolor=GRAY, markersize=4.5, zorder=4, clip_on=False)
    for p in stable: ax.plot(*p, "o", color=ORANGE, markersize=5.5, zorder=5, clip_on=False)
    for p in unstable: ax.plot(*p, "o", color="white", markeredgecolor=ORANGE, markeredgewidth=1.4, markersize=5.5, zorder=5)
    ax.set_xlim(0, HI); ax.set_ylim(0, HI); ax.set_aspect("equal", "box"); ax.set_xticks([0, 0.5, 1]); ax.set_yticks([0, 0.5, 1])
    ax.set_xlabel(r"$x_1$", labelpad=1); ax.set_ylabel(r"$x_2$", labelpad=2); ax.set_title(title, fontsize=10)
    for s in ("top", "right"): ax.spines[s].set_visible(False)

fig, axes = plt.subplots(1, 2, figsize=(5.6, 2.75))
panel(axes[0], 0.5, [(0.8, 0.4)], [], r"$w=0.5$: both neurons are active")
panel(axes[1], 2.0, [(1.0, 0.0), (0.0, 0.8)], [(0.2, 0.4)], r"$w=2$: winner-take-all")
for sign in (-1, 1):                                                          # solutions that converge to the saddle point:
    x = np.array([0.2, 0.4]) + sign*1e-4*np.array([1.0, 1.0]); path = [x]     # integrate backward in time from the saddle
    while 0 <= x[0] and max(x) <= HI:
        x = x - 0.002*(-x + relu(-2*x[::-1] + np.array(u))); path.append(x)
    path = np.array(path); axes[1].plot(*path[(path[:, 0] >= 0) & (path.max(axis=1) <= HI)].T, color=GRAY, linewidth=1.5, linestyle="--", zorder=2)
fig.tight_layout(pad=0.3, w_pad=2.0)
fig.savefig(os.path.join(OUTDIR, "lateral-inhibition-phasep.pdf"))
