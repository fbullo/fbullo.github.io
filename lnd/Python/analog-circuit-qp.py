# Python script of the textbook "Lectures on Neural Dynamics",
# by Francesco Bullo, https://fbullo.github.io/lnd

"""Hopfield network that solves a quadratic program with four inequality constraints.
The feasible polygon is the one of the experiment by Vichik and Borrelli (2014, Section 7.3).
The network has one neuron per constraint, and its outputs are the Lagrange multipliers.
Left: primal variables z(t) for four initial conditions, without and with errors up to 10 percent in the weights.
Right: multipliers y(t) for equal and for different time constants.  Output: analog-circuit-qp.pdf, beside this script."""
import os
import numpy as np
import matplotlib.pyplot as plt
from scipy.integrate import solve_ivp

plt.rcParams.update({"text.usetex": True, "font.family": "serif", "font.serif": ["Computer Modern Roman"],
                     "text.latex.preamble": r"\usepackage{amsmath,amssymb,amsfonts}",
                     "font.size": 10, "axes.labelsize": 10, "xtick.labelsize": 9, "ytick.labelsize": 9})
BLUE, ORANGE, GRAY = "#006CD4", "#d35000", "#4d4d4d"
OUTDIR = os.path.dirname(os.path.abspath(__file__))
A = np.array([[5/12, -1], [-1, 0], [5/2, 1], [0, 1]]); b = np.array([35/12, 5, 35/2, 5])
s = np.linalg.norm(A, axis=1); A, b = A/s[:, None], b/s          # rows of unit norm
r, eps = np.array([9.0, 0.0]), 0.05                              # minimize |z - r|^2/2 subject to A z <= b
Q = A @ A.T + eps*np.eye(4); W = np.eye(4) - Q; u = A @ r - b
relu = lambda x: np.maximum(x, 0)
primal = lambda x: r[:, None] - A.T @ relu(x)

def run(W, x0, T=np.ones(4), tf=60):
    return solve_ivp(lambda t, x: (-x + W @ relu(x) + u)/T, (0, tf), x0, max_step=0.02, rtol=1e-8, atol=1e-10)

rng = np.random.default_rng(4); WE = W*(1 + 0.10*rng.uniform(-1, 1, (4, 4)))
fig, ax = plt.subplots(1, 2, figsize=(6.3, 2.3), gridspec_kw={"width_ratios": [1.15, 1]}); a = ax[0]
V = np.array([[7, 0], [5, 5], [-5, 5], [-5, -5]]); a.fill(V[:, 0], V[:, 1], facecolor="#e6e6e6", edgecolor=GRAY, linewidth=0.9)
for x0 in ([0, 0, 0, 9], [10, 0, 0, 0], [0, 0, 14, 0], [0, 12, 0, 0]):
    for M, c, st in ((W, BLUE, "-"), (WE, ORANGE, (0, (4, 2)))):
        S = run(M, np.array(x0, float)); z = primal(S.y); a.plot(z[0], z[1], color=c, linewidth=1.1, linestyle=st)
    a.plot(*primal(np.array(x0, float)[:, None]), "o", color=BLUE, markersize=3)
zs = primal(run(W, np.zeros(4), tf=400).y[:, -1:]); zE = primal(run(WE, np.zeros(4), tf=400).y[:, -1:])
a.plot(*r, "x", color="black", markersize=5); a.text(8.7, 1.0, "$r$"); a.plot(*zs, "o", color="black", markersize=4, zorder=5)
a.text(3.9, 0.7, r"$z^\star$"); a.text(-4.6, 3.6, "feasible set", color=GRAY)
a.set_xlabel("$z_1$", labelpad=1); a.set_ylabel("$z_2$", labelpad=1); a.set_aspect("equal", adjustable="datalim")
T = np.array([1, 0.5, 2, 3.0]); a = ax[1]
for M, st, TT in ((W, "-", np.ones(4)), (W, (0, (4, 2)), T)):
    S = run(M, np.array([0, 0, 8, 6.0]), TT, 15)
    for i, c in zip((0, 2, 3), (BLUE, ORANGE, GRAY)): a.plot(S.t, relu(S.y[i]), color=c, linewidth=1.1, linestyle=st)
a.set_xlim(0, 12); a.set_ylim(-0.2, 8.4); a.set_xlabel(r"time $t/\tau$", labelpad=1); a.set_ylabel("multipliers", labelpad=2)
ys = relu(run(W, np.zeros(4), tf=400).y[:, -1])
a.text(8.5, ys[2] + 0.35, "$y_3$", color=ORANGE); a.text(8.5, ys[0] + 0.3, "$y_1$", color=BLUE); a.text(0.75, 0.55, "$y_4$", color=GRAY)
for q in ax:
    for sp in ("top", "right"): q.spines[sp].set_visible(False)
print("z* =", zs.ravel(), " with errors", zE.ravel(), " y* =", ys, " mu =", np.linalg.eigvalsh(Q)[0], "|WE-W|", np.linalg.norm(WE-W, 2))
fig.tight_layout(pad=0.3, w_pad=1.5); fig.savefig(os.path.join(OUTDIR, "analog-circuit-qp.pdf"))
