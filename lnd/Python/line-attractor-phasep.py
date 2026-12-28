# Python script of the textbook "Lectures on Neural Dynamics",
# by Francesco Bullo, https://fbullo.github.io/lnd

"""Phase portraits of two networks with a continuum of equilibria (one script, one PDF).
Left: linear network tau dx/dt = -x + W x, where W has the simple eigenvalue 1 (line of equilibria).
Right: two rectified linear units with mutual inhibition, tau dx_i/dt = -x_i + relu(-x_j + b)
(segment of equilibria).  Output: line-attractor-phasep.pdf, written beside this script."""
import os
import numpy as np
import matplotlib.pyplot as plt

plt.rcParams.update({"text.usetex": True, "font.family": "serif", "font.serif": ["Computer Modern Roman"],
                     "text.latex.preamble": r"\usepackage{amsmath,amssymb,amsfonts}",
                     "font.size": 10, "axes.labelsize": 10, "xtick.labelsize": 9, "ytick.labelsize": 9})
BLUE, LIGHTBLUE, ORANGE, GRAY = "#002447", "#0085ff", "#d35000", "#4d4d4d"
OUTDIR = os.path.dirname(os.path.abspath(__file__))
relu = lambda z: np.maximum(z, 0.0)

fig, axes = plt.subplots(1, 2, figsize=(6.3, 3.0))

def frame(ax, lo, hi, xlab, ylab):
    """Axes with arrows that extend beyond the region of the stream lines, so that the labels touch no line."""
    e = 0.11*(hi - lo)
    ax.set_xlim(lo, hi + e); ax.set_ylim(lo, hi + e); ax.set_aspect("equal", "box"); ax.axis("off")
    ax.annotate("", xy=(hi + e, 0), xytext=(lo, 0), arrowprops=dict(arrowstyle="->", color="black", linewidth=0.9))
    ax.annotate("", xy=(0, hi + e), xytext=(0, lo), arrowprops=dict(arrowstyle="->", color="black", linewidth=0.9))
    ax.text(hi + 0.95*e, -0.25*e, xlab, ha="right", va="top")
    ax.text(-0.25*e, hi + 0.95*e, ylab, ha="right", va="top")

def trajectories(ax, f, starts, T=12.0, dt=0.01):
    for x0 in starts:
        x = np.array(x0, dtype=float); path = [x.copy()]
        for _ in range(int(T/dt)):
            x = x + dt*f(x); path.append(x.copy())
        path = np.array(path)
        ax.plot(path[:, 0], path[:, 1], color=BLUE, linewidth=1.3, zorder=3)
        k = max(1, int(0.35*np.searchsorted(-np.linalg.norm(path - path[-1], axis=1), -0.05*np.linalg.norm(path[0]-path[-1]))))
        ax.annotate("", xy=path[k+3], xytext=path[k], arrowprops=dict(arrowstyle="-|>", color=BLUE, linewidth=1.3), zorder=3)
        ax.plot(*path[0], "o", color="white", markeredgecolor=GRAY, markersize=4.5, zorder=4)
        ax.plot(*path[-1], "o", color=ORANGE, markersize=4.5, zorder=5)

# Left panel: W has eigenvalues 1 (right eigenvector r = (2,1)) and 0 (eigenvector (2,-1))
W = np.array([[0.5, 1.0], [0.25, 0.5]])
ax = axes[0]; lo, hi = -2.0, 2.0
frame(ax, lo, hi, r"$x_1$", r"$x_2$")
g = np.linspace(lo, hi, 60); X1, X2 = np.meshgrid(g, g)
U = -X1 + W[0, 0]*X1 + W[0, 1]*X2; V = -X2 + W[1, 0]*X1 + W[1, 1]*X2
ax.streamplot(X1, X2, U, V, density=0.9, color=LIGHTBLUE, linewidth=0.6, arrowsize=0.7, zorder=1)
s = np.array([lo, hi]); ax.plot(s, s/2.0, color=ORANGE, linewidth=2.4, zorder=2)
trajectories(ax, lambda x: -x + W @ x, [(-1.6, 1.5), (0.2, 1.7), (1.7, -0.6), (-0.4, -1.7)])
ax.set_title(r"line of equilibria", fontsize=10, pad=2)

# Right panel: two rectified linear units with mutual inhibition and input b = 1
b = 1.0
ax = axes[1]; lo, hi = -0.5, 1.7
frame(ax, lo, hi, r"$x_1$", r"$x_2$")
g = np.linspace(lo, hi, 60); X1, X2 = np.meshgrid(g, g)
U = -X1 + relu(-X2 + b); V = -X2 + relu(-X1 + b)
ax.streamplot(X1, X2, U, V, density=0.9, color=LIGHTBLUE, linewidth=0.6, arrowsize=0.7, zorder=1)
ax.plot([0, b], [b, 0], color=ORANGE, linewidth=2.4, zorder=2)
trajectories(ax, lambda x: -x + relu(-x[::-1] + b), [(0.1, 0.15), (0.95, 0.9), (1.5, 0.6), (0.35, 1.55), (-0.35, 0.3)])
ax.set_title(r"segment of equilibria", fontsize=10, pad=2)

fig.subplots_adjust(left=0.01, right=0.99, bottom=0.02, top=0.92, wspace=0.08)
fig.savefig(os.path.join(OUTDIR, "line-attractor-phasep.pdf"))
