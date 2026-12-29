# Python script of the textbook "Lectures on Neural Dynamics",
# by Francesco Bullo, https://fbullo.github.io/lnd

"""Simulation of five neurons that inhibit each other, with the forward Euler method.
Firing-rate model with rectified linear units, unit dissipation, weights -w between different neurons and step h = 0.05 tau.
Output: wta-simulation.pdf, written beside this script."""
import os
import numpy as np
import matplotlib.pyplot as plt

plt.rcParams.update({"text.usetex": True, "font.family": "serif", "font.serif": ["Computer Modern Roman"],
                     "text.latex.preamble": r"\usepackage{amsmath,amssymb,amsfonts}",
                     "font.size": 10, "axes.labelsize": 10, "xtick.labelsize": 9, "ytick.labelsize": 9})
BLUE, GRAY = "#006CD4", "#4d4d4d"
OUTDIR = os.path.dirname(os.path.abspath(__file__))
n, u, alpha, steps = 5, np.array([1.0, 0.9, 0.8, 0.7, 0.6]), 0.05, 800

def simulate(w, x0):
    W, x = -w*(np.ones((n, n)) - np.eye(n)), np.empty((steps + 1, n)); x[0] = x0
    for k in range(steps): x[k + 1] = (1 - alpha)*x[k] + alpha*np.maximum(W @ x[k] + u, 0)
    return x

cases = [(2.0, np.zeros(n), r"$w=2$, $x(0)=0$"), (2.0, 0.5*np.eye(n)[4], r"$w=2$, $x(0)=0.5\,\mathrm{e}_5$"), (0.2, np.zeros(n), r"$w=0.2$, $x(0)=0$")]
fig, axes = plt.subplots(1, 3, figsize=(6.3, 1.95), sharey=True)
for (w, x0, title), ax in zip(cases, axes):
    x = simulate(w, x0); print("w =", w, " final state", x[-1].round(4))
    for i in range(n):
        ax.plot(alpha*np.arange(steps + 1), x[:, i], color=BLUE, linewidth=1.3, alpha=1 - 0.17*i)
    top = [i for i in range(n) if x[-1, i] > 1e-3]
    for i in top: ax.text(20.4, x[-1, i], "%d" % (i + 1), va="center", fontsize=8.5, color=GRAY)
    ax.set_xlim(0, 20); ax.set_ylim(-0.03, 1.05); ax.set_xticks([0, 10, 20]); ax.set_title(title, fontsize=10); ax.set_xlabel(r"time $t/\tau$", labelpad=1)
    for s in ("top", "right"): ax.spines[s].set_visible(False)
axes[0].set_ylabel(r"activations $x_i$", labelpad=2)
fig.tight_layout(pad=0.3, w_pad=1.6)
fig.savefig(os.path.join(OUTDIR, "wta-simulation.pdf"))
