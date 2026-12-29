# Python script of the textbook "Lectures on Neural Dynamics",
# by Francesco Bullo, https://fbullo.github.io/lnd

"""The same network as a firing-rate model and as a Hopfield model: two neurons that inhibit each other.
Weights w12 = w21 = -2, inputs u = (1, 1), rectified linear units, unit dissipation and unit time constant.
Output: hopfield-vs-firing-rate.pdf, written beside this script."""
import os
import numpy as np
import matplotlib.pyplot as plt
from scipy.integrate import solve_ivp

plt.rcParams.update({"text.usetex": True, "font.family": "serif", "font.serif": ["Computer Modern Roman"],
                     "text.latex.preamble": r"\usepackage{amsmath,amssymb,amsfonts}",
                     "font.size": 10, "axes.labelsize": 10, "xtick.labelsize": 9, "ytick.labelsize": 9})
BLUE, GRAY = "#006CD4", "#4d4d4d"
OUTDIR = os.path.dirname(os.path.abspath(__file__))
W, u, relu = np.array([[0, -2.0], [-2.0, 0]]), np.array([1.0, 1.0]), lambda y: np.maximum(y, 0)
t, opt = np.linspace(0, 8, 401), dict(rtol=1e-9, atol=1e-11, max_step=0.05)
xF0 = np.array([0.3, 0.1]); xH0 = W @ xF0 + u
xF = solve_ivp(lambda _, x: -x + relu(W @ x + u), (0, 8), xF0, t_eval=t, **opt).y
xH = solve_ivp(lambda _, x: -x + W @ relu(x) + u, (0, 8), xH0, t_eval=t, **opt).y
print("x_H(0) =", xH0, " final x_FR =", xF[:, -1].round(3), " final x_H =", xH[:, -1].round(3), " largest |x_H - W x_FR - u| =", np.abs(xH - W @ xF - u[:, None]).max())

fig, axes = plt.subplots(1, 2, figsize=(5.6, 1.95))
for ax, x, title in ((axes[0], xF, r"firing rates $x_{\textup{FR}}(t)$"), (axes[1], xH, r"membrane potentials $x_{\textup{H}}(t)$")):
    ax.axhline(0, color=GRAY, linewidth=0.6)
    ax.plot(t, x[0], color=BLUE, linewidth=1.6); ax.plot(t, x[1], color=BLUE, linewidth=1.6, linestyle="--")
    ax.text(8.1, x[0, -1], "neuron 1", va="center", fontsize=9); ax.text(8.1, x[1, -1], "neuron 2", va="center", fontsize=9)
    ax.set_title(title, fontsize=10); ax.set_xlabel(r"time $t/\tau$", labelpad=1); ax.set_xlim(0, 8); ax.set_ylim(-1.15, 1.15); ax.set_yticks([-1, 0, 1])
    for s in ("top", "right"): ax.spines[s].set_visible(False)
fig.tight_layout(pad=0.3, w_pad=1.5)
fig.savefig(os.path.join(OUTDIR, "hopfield-vs-firing-rate.pdf"))
