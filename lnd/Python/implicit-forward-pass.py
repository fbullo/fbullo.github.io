# Python script of the textbook "Lectures on Neural Dynamics",
# by Francesco Bullo, https://fbullo.github.io/lnd

"""Forward pass of the implicit layer z = relu(W z + u) with W = [[0, 4], [-1, 0]] and u = (1, 2).
The matrix W - I is Hurwitz diagonally stable, and the hidden state is z = (9/5, 1/5).
Orange: the iteration z(k+1) = relu(W z(k) + u) from z(0) = 0, which enters a cycle of period 4.
Blue: the solution of the firing-rate model dz/dt = -z + relu(W z + u) from z(0) = 0.
Left: the plane of the two hidden units.  Right: distance from the hidden state.
Output: implicit-forward-pass.pdf, written beside this script."""
import os
import numpy as np
import matplotlib.pyplot as plt
from scipy.integrate import solve_ivp

plt.rcParams.update({"text.usetex": True, "font.family": "serif", "font.serif": ["Computer Modern Roman"],
                     "text.latex.preamble": r"\usepackage{amsmath,amssymb,amsfonts}",
                     "font.size": 10, "axes.labelsize": 10, "xtick.labelsize": 9, "ytick.labelsize": 9})
BLUE, LIGHTBLUE, ORANGE, GRAY, LIGHTGRAY = "#006CD4", "#58b1ff", "#d35000", "#4d4d4d", "#8c8c8c"
DARKORANGE = "#b84500"                      # orange for text, with contrast 4.5:1 on white
OUTDIR = os.path.dirname(os.path.abspath(__file__))

W = np.array([[0.0, 4.0], [-1.0, 0.0]]); u = np.array([1.0, 2.0])
relu = lambda v: np.maximum(v, 0.0)
zstar = np.linalg.solve(np.eye(2) - W, u)          # both hidden units are active at the solution
assert np.allclose(zstar, relu(W @ zstar + u))
K = 12
it = [np.zeros(2)]
for k in range(K):
    it.append(relu(W @ it[-1] + u))
it = np.array(it)
sol = solve_ivp(lambda t, z: -z + relu(W @ z + u), (0, K), np.zeros(2), max_step=0.01, rtol=1e-10, atol=1e-12)
print("hidden state", zstar, "last iterates", it[-4:].tolist(), "final distance of the solution", np.linalg.norm(sol.y[:, -1] - zstar))

fig, (ax, bx) = plt.subplots(1, 2, figsize=(6.6, 2.6), gridspec_kw=dict(width_ratios=[1.15, 1]))
ax.plot(it[:, 0], it[:, 1], color=ORANGE, linewidth=0.8, linestyle=(0, (4, 2)), marker="s", markersize=3.5)
for k in range(5):
    p, q = it[k], it[k + 1]; m = 0.55*p + 0.45*q
    ax.annotate("", xy=m + 0.02*(q - p), xytext=m - 0.02*(q - p), arrowprops=dict(arrowstyle="-|>", color=ORANGE, linewidth=0.8))
ax.plot(sol.y[0], sol.y[1], color=BLUE, linewidth=1.5)
ax.plot(*zstar, "o", color="black", markersize=5)
ax.set_xlim(-0.5, 9.6); ax.set_ylim(-0.15, 2.25); ax.set_xlabel(r"$z_1$"); ax.set_ylabel(r"$z_2$", labelpad=2)
ax.text(9.1, 1.14, r"$k=2$", ha="right", va="bottom", fontsize=9); ax.text(1.15, 2.0, r"$k=1$", ha="left", va="center", fontsize=9)
bx.semilogy(np.arange(K + 1), np.linalg.norm(it - zstar, axis=1), color=ORANGE, linewidth=0.8, linestyle=(0, (4, 2)), marker="s", markersize=3.5)
bx.semilogy(sol.t, np.linalg.norm(sol.y.T - zstar, axis=1), color=BLUE, linewidth=1.5)
bx.set_ylim(1e-5, 30); bx.set_xlim(0, K); bx.set_xticks(range(0, K + 1, 2))
bx.set_xlabel(r"iteration $k$ and time $t$"); bx.set_ylabel(r"distance from $z$", labelpad=2)
bx.text(7.0, 6.5, "iteration", color=DARKORANGE, ha="center", va="bottom", fontsize=9)
bx.text(6.4, 3e-3, "firing-rate model", color=BLUE, ha="left", va="bottom", fontsize=9)
fig.tight_layout(pad=0.3, w_pad=1.4)
fig.savefig(os.path.join(OUTDIR, "implicit-forward-pass.pdf"))
