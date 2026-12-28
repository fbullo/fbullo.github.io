# Python script of the textbook "Lectures on Neural Dynamics",
# by Francesco Bullo, https://fbullo.github.io/lnd

"""Limit cycle of a linear-threshold network whose matrix W - I is totally Hurwitz.

Data from S. Sabau, arXiv 2612.10134, equation (2).
Output: totally-Hurwitz-cycle.pdf, written beside this script.
"""
import os
import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
import numpy as np
from scipy.integrate import solve_ivp

plt.rcParams.update({"text.usetex": True, "font.family": "serif", "font.serif": ["Computer Modern Roman"],
                     "text.latex.preamble": r"\usepackage{amsmath,amssymb,amsfonts}",
                     "font.size": 10, "axes.labelsize": 10, "xtick.labelsize": 9, "ytick.labelsize": 9})
BLUE, ORANGE, GRAY = "#006CD4", "#b84500", "#4d4d4d"
OUTDIR = os.path.dirname(os.path.abspath(__file__))

W = np.array([[-114, -38, 57], [76, 19, 57], [0, -76, 19]]) / 20
u = np.array([-18, -56, 77]) / 20
xstar = np.linalg.solve(np.eye(3) - W, u)
f = lambda t, x: -x + np.maximum(W @ x + u, 0)

T = 50


def solve(x0):
    s = solve_ivp(f, (0, T), x0, method="DOP853", rtol=1e-11, atol=1e-13, max_step=0.005)
    return s.t, s.y, np.linalg.norm(s.y - xstar[:, None], axis=0)


fig, (a, b) = plt.subplots(1, 2, figsize=(6.6, 2.5))
runs = [(np.zeros(3), BLUE, "-"), (xstar + [0, 0.1, 0], ORANGE, "-"), (xstar + [0, 0.001, 0], GRAY, (0, (4, 1.5)))]
for k, (x0, c, st) in enumerate(runs):
    t, x, d = solve(x0)
    late = d[t > T - 4]
    print(k, "distance on the last 4 time units:", late.min(), late.max())
    assert (late.min() > 0.25) if k < 2 else (late.max() < 1e-4)
    if k < 2:
        a.plot(x[1][t < 10], x[2][t < 10], color=c, linewidth=0.9)
    if k == 0:
        a.plot(x[1][t > T - 2], x[2][t > T - 2], color="black", linewidth=2.0, zorder=4)
    b.semilogy(t, d, color=c, linewidth=1.3, linestyle=st)
a.plot(xstar[1], xstar[2], "ko", markersize=4, zorder=5)
a.annotate(r"$x^\star$", xstar[1:], xytext=(0.4, 0.25), textcoords="data", ha="center", va="center",
           arrowprops={"arrowstyle": "-", "linewidth": 0.5, "shrinkB": 3})
a.set_xlabel(r"$x_2$"); a.set_ylabel(r"$x_3$")
b.set_xlabel(r"time $t$"); b.set_ylabel(r"$\|x(t)-x^\star\|_2$"); b.set_xlim(0, T); b.set_ylim(1e-5, 3)
for ax in (a, b):
    ax.spines[["top", "right"]].set_visible(False)
fig.tight_layout()
fig.savefig(os.path.join(OUTDIR, "totally-Hurwitz-cycle.pdf"))
