# Python script of the textbook "Lectures on Neural Dynamics",
# by Francesco Bullo, https://fbullo.github.io/lnd

"""Solutions of the threshold-linear network of a directed graph, x' = -x + relu(W x + 1), with weak inhibition
w_ij = -1 + eps if the graph has the edge j -> i and strong inhibition w_ij = -1 - delta otherwise (eps = 1/4, delta = 1/2).
Left: a graph with seven neurons whose reduced graph is the clique {4, 5}. Right: the cycle 1 -> 2 -> 3 -> 1 with an
additional neuron 4 and the edges 1 -> 4 -> 2; neuron 2 dominates neuron 4.
Output: graph-networks.pdf, written beside this script."""
import os
import numpy as np
import matplotlib.pyplot as plt
from scipy.integrate import solve_ivp

plt.rcParams.update({"text.usetex": True, "font.family": "serif", "font.serif": ["Computer Modern Roman"],
                     "text.latex.preamble": r"\usepackage{amsmath,amssymb,amsfonts}",
                     "font.size": 10, "axes.labelsize": 10, "xtick.labelsize": 9, "ytick.labelsize": 9})
BLUE, DARKBLUE, ORANGE, GRAY = "#006CD4", "#00325e", "#b84500", "#4d4d4d"
OUTDIR = os.path.dirname(os.path.abspath(__file__))
EPS, DELTA, T = 0.25, 0.5, 40.0


def network(n, edges):
    W = np.full((n, n), -1 - DELTA)
    for j, i in edges:
        W[i - 1, j - 1] = -1 + EPS
    np.fill_diagonal(W, 0)
    return W


def solve(W, x0):
    return solve_ivp(lambda t, x: -x + np.maximum(W @ x + 1, 0), (0, T), x0, max_step=0.05, rtol=1e-9, atol=1e-11)


fig, (ax0, ax1) = plt.subplots(1, 2, figsize=(6.6, 2.3), sharey=True)

seven = [(7, 2), (2, 7), (7, 6), (2, 6), (2, 1), (6, 1), (1, 3), (3, 1), (3, 2), (3, 4), (6, 5), (5, 1), (1, 4), (4, 5), (5, 4)]
s = solve(network(7, seven), [0.1, 0.35, 0.5, 0.02, 0.0, 0.05, 0.6])
for i in (1, 2, 3, 6, 7):
    ax0.plot(s.t, s.y[i - 1], color=GRAY, linewidth=1.0, linestyle=(0, (4, 1.5)))
ax0.plot(s.t, s.y[3], color=BLUE, linewidth=1.6); ax0.plot(s.t, s.y[4], color=ORANGE, linewidth=1.6)
xstar = 1/(1 + 2*(1 - EPS)/EPS)/EPS
assert np.allclose(s.y[[3, 4], -1], xstar, atol=1e-3) and s.y[[0, 1, 2, 5, 6], -1].max() < 1e-3
ax0.text(15.6, 0.735, r"$x_4$", ha="left", va="bottom", color=BLUE)
ax0.text(16.2, 0.43, r"$x_5$", ha="left", va="center", color=ORANGE)
ax0.text(27, 0.03, r"$x_1,x_2,x_3,x_6,x_7$", ha="center", va="bottom", color=GRAY)

s = solve(network(4, [(1, 2), (2, 3), (3, 1), (1, 4), (4, 2)]), [0.3, 0.2, 0.25, 0.4])
for i, c, st in ((1, BLUE, "-"), (2, ORANGE, "-"), (3, DARKBLUE, (0, (1.2, 1))), (4, GRAY, (0, (4, 1.5)))):
    ax1.plot(s.t, s.y[i - 1], color=c, linewidth=1.6 if i < 4 else 1.3, linestyle=st)
for i, c in ((1, BLUE), (2, ORANGE), (3, DARKBLUE), (4, GRAY)):
    late = s.t > 26; k = np.where(late)[0][0]; y = s.y[i - 1]
    p = next(m for m in range(k, len(y) - 1) if y[m] >= y[m - 1] and y[m] > y[m + 1])
    ax1.text(s.t[p], y[p] + (0.02 if i < 4 else 0.05), rf"$x_{i}$", ha="center", va="bottom", color=c,
             bbox=dict(facecolor="white", edgecolor="none", pad=0.6) if i == 4 else None)
for ax in (ax0, ax1):
    ax.set_xlim(0, T); ax.set_ylim(0, 0.8); ax.set_xlabel(r"time $t/\tau$", labelpad=2); ax.set_yticks([0, 0.2, 0.4, 0.6, 0.8])
    for sp in ("top", "right"): ax.spines[sp].set_visible(False)
ax0.set_ylabel("activity")
fig.tight_layout(pad=0.3, w_pad=1.6)
fig.savefig(os.path.join(OUTDIR, "graph-networks.pdf"))
