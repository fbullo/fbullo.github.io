# Python script of the textbook "Lectures on Neural Dynamics",
# by Francesco Bullo, https://fbullo.github.io/lnd

"""A ring of equilibria in a network of five neurons with the activation function phi(x) = x - x^3/3
and the weights (J0 + J1 cos(theta_i - theta_j))/5, J0 = -1, J1 = 12/5.
Left: the network (orange: excitatory self-connections, blue: inhibitory synapses, width = strength).
Right: solutions from random initial conditions in the coordinates a = (2/5) sum_j x_j cos(theta_j)
and b = (2/5) sum_j x_j sin(theta_j); the circle of radius sqrt(2/3) is the ring of equilibria.
Output: ring-finite-five.pdf, written beside this script."""
import os
import numpy as np
import matplotlib.pyplot as plt
from scipy.integrate import solve_ivp

plt.rcParams.update({"text.usetex": True, "font.family": "serif", "font.serif": ["Computer Modern Roman"],
                     "text.latex.preamble": r"\usepackage{amsmath,amssymb,amsfonts}",
                     "font.size": 10, "axes.labelsize": 10, "xtick.labelsize": 9, "ytick.labelsize": 9})
BLUE, LIGHTBLUE, ORANGE, GRAY = "#006CD4", "#58b1ff", "#d35000", "#4d4d4d"
OUTDIR = os.path.dirname(os.path.abspath(__file__))
N, J0, J1 = 5, -1.0, 2.4
th = 2*np.pi*np.arange(1, N + 1)/N
W = (J0 + J1*np.cos(th[:, None] - th[None, :]))/N
phi = lambda x: x - x**3/3
rbar = np.sqrt(2.0/3.0)

fig = plt.figure(figsize=(6.3, 2.75))
ax0 = fig.add_axes([0.02, 0.02, 0.42, 0.96]); ax1 = fig.add_axes([0.56, 0.16, 0.40, 0.80])

# Left: the five neurons at the angles theta_i (angle measured counterclockwise from the horizontal axis)
px, py = np.cos(th), np.sin(th)
for i in range(N):
    for j in range(i + 1, N):
        ax0.plot([px[i], px[j]], [py[i], py[j]], color=BLUE, linewidth=0.7 + 4.5*abs(W[i, j]), solid_capstyle="round", zorder=1)
for i in range(N):
    c = 1.27*np.array([px[i], py[i]]); loop = plt.Circle(c, 0.2, fill=False, color=ORANGE, linewidth=0.7 + 4.5*abs(W[i, i]), zorder=1)
    ax0.add_patch(loop)
    ax0.plot(px[i], py[i], "o", color="white", markeredgecolor=GRAY, markersize=17, zorder=3)
    ax0.text(px[i], py[i], rf"${i+1}$", ha="center", va="center", zorder=4)
ax0.set_xlim(-1.55, 1.55); ax0.set_ylim(-1.55, 1.55); ax0.set_aspect("equal"); ax0.axis("off")

# Right: solutions in the plane of the first harmonic
rng = np.random.default_rng(2)
c, s = np.cos(th), np.sin(th)
ang = np.linspace(0, 2*np.pi, 400)
ax1.plot(rbar*np.cos(ang), rbar*np.sin(ang), color=ORANGE, linewidth=2.4, zorder=2)
for k in range(14):
    x0 = rng.uniform(-1, 1, N)
    sol = solve_ivp(lambda t, x: -x + W @ phi(x), (0, 40), x0, max_step=0.05, rtol=1e-9, atol=1e-11)
    a = 2*(sol.y*c[:, None]).mean(axis=0); b = 2*(sol.y*s[:, None]).mean(axis=0)
    ax1.plot(a, b, color=BLUE, linewidth=1.1, zorder=3)
    ax1.plot(a[0], b[0], "o", color="white", markeredgecolor=GRAY, markersize=4, zorder=4)
    ax1.plot(a[-1], b[-1], "o", color=ORANGE, markeredgecolor="#752d00", markersize=4.5, zorder=5)
    assert abs(np.hypot(a[-1], b[-1]) - rbar) < 1e-4
ax1.set_xlim(-1.15, 1.15); ax1.set_ylim(-1.15, 1.15); ax1.set_aspect("equal")
ax1.set_xticks([-1, 0, 1]); ax1.set_yticks([-1, 0, 1])
ax1.set_xlabel(r"$a=\frac{2}{5}\sum_j x_j\cos\theta_j$", labelpad=2); ax1.set_ylabel(r"$b=\frac{2}{5}\sum_j x_j\sin\theta_j$", labelpad=1)
for sp in ("top", "right"): ax1.spines[sp].set_visible(False)

fig.savefig(os.path.join(OUTDIR, "ring-finite-five.pdf"))
