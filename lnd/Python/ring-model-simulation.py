# Python script of the textbook "Lectures on Neural Dynamics",
# by Francesco Bullo, https://fbullo.github.io/lnd

"""Solutions of the ring model with the kernel w(theta) = J0 + J1 cos(theta) and rectified linear units.
Left and center: firing rates phi(x(theta,t)) from two initial profiles; the two solutions converge
to two profiles of the ring of equilibria.  Right: phase portrait of the planar system for the mean m
and the amplitude r.  Output: ring-model-simulation.pdf, written beside this script."""
import os
import numpy as np
import matplotlib.pyplot as plt
from matplotlib.colors import LinearSegmentedColormap
from scipy.integrate import solve_ivp
from scipy.optimize import brentq

plt.rcParams.update({"text.usetex": True, "font.family": "serif", "font.serif": ["Computer Modern Roman"],
                     "text.latex.preamble": r"\usepackage{amsmath,amssymb,amsfonts}",
                     "font.size": 10, "axes.labelsize": 10, "xtick.labelsize": 9, "ytick.labelsize": 9})
BLUE, LIGHTBLUE, ORANGE, GRAY = "#002447", "#0085ff", "#d35000", "#4d4d4d"
CMAP = LinearSegmentedColormap.from_list("fbblues", ["#ffffff", "#58b1ff", "#006CD4", "#002447"])
OUTDIR = os.path.dirname(os.path.abspath(__file__))
J0, J1, u0, tau = -6.0, 8.0, 1.0, 1.0
relu = lambda z: np.maximum(z, 0.0)

# ring model on a grid of N angles
N = 256; th = -np.pi + 2*np.pi*np.arange(N)/N
K = (J0 + J1*np.cos(th[:, None] - th[None, :]))/N
rng = np.random.default_rng(4)
def solve(x0, T=6.0):
    ts = np.linspace(0, T, 361)
    return ts, solve_ivp(lambda t, x: (-x + K @ relu(x) + u0)/tau, (0, T), x0, t_eval=ts, rtol=1e-8, atol=1e-10, max_step=0.05).y
starts = [0.6 + 0.5*np.cos(th + 1.9) + 0.25*rng.standard_normal(N), 0.6 + 0.5*np.cos(th - 1.1) + 0.25*rng.standard_normal(N)]

# planar system for (m, r)
def F(m, r):
    if r <= 1e-12 or m >= r: return max(m, 0.0), (r/2 if m >= r else 0.0)
    if m <= -r: return 0.0, 0.0
    a = np.arccos(-m/r)
    return (m*a + r*np.sin(a))/np.pi, (m*np.sin(a) + r*(a/2 + np.sin(2*a)/4))/np.pi
def planar(t, z):
    f0, f1 = F(z[0], z[1]); return [(-z[0] + u0 + J0*f0)/tau, (-z[1] + J1*f1)/tau]
thc = brentq(lambda a: J1/(2*np.pi)*(a - 0.5*np.sin(2*a)) - 1.0, 1e-6, np.pi - 1e-6)
rbar = u0/(-np.cos(thc) - J0/np.pi*(np.sin(thc) - thc*np.cos(thc))); mbar = -rbar*np.cos(thc)

fig = plt.figure(figsize=(6.3, 2.3))
axs = [fig.add_axes([0.075, 0.2, 0.235, 0.68]), fig.add_axes([0.335, 0.2, 0.235, 0.68])]
cax = fig.add_axes([0.578, 0.2, 0.012, 0.68]); axp = fig.add_axes([0.735, 0.2, 0.255, 0.68])
for k, (ax, x0) in enumerate(zip(axs, starts)):
    ts, X = solve(x0)
    im = ax.pcolormesh(ts, th, relu(X), cmap=CMAP, vmin=0, vmax=1.4, shading="auto", rasterized=True)
    ax.set_yticks([-np.pi, 0, np.pi]); ax.set_yticklabels([r"$-\pi$", r"$0$", r"$\pi$"] if k == 0 else [])
    ax.set_xticks([0, 2, 4, 6]); ax.set_xlabel(r"time $t/\tau$", labelpad=1)
    if k == 0: ax.set_ylabel(r"angle $\theta$", labelpad=-4)
    psi = th[np.argmax(X[:, -1])]; print(f"initial profile {k+1}: final angle psi = {psi:+.3f}")
cb = fig.colorbar(im, cax=cax); cb.set_ticks([0, 0.7, 1.4]); cb.ax.tick_params(labelsize=9, pad=1)
fig.text(0.3225, 0.93, r"firing rates $\phi(x(\theta,t))$ from two initial profiles", ha="center", va="bottom", fontsize=10)

# Right: phase portrait of the planar system
mg = np.linspace(-2.2, 1.2, 80); rg = np.linspace(0.0, 3.6, 80); M, R = np.meshgrid(mg, rg)
U = np.zeros_like(M); V = np.zeros_like(M)
for i in range(M.shape[0]):
    for j in range(M.shape[1]):
        U[i, j], V[i, j] = planar(0, [M[i, j], R[i, j]])
axp.streamplot(M, R, U, V, density=0.75, color=LIGHTBLUE, linewidth=0.6, arrowsize=0.7)
for z0 in ([1.0, 0.25], [-2.0, 3.4], [0.9, 3.3], [-1.9, 0.5]):
    s = solve_ivp(planar, (0, 30), z0, max_step=0.02)
    axp.plot(s.y[0], s.y[1], color=BLUE, linewidth=1.3); axp.plot(*z0, "o", color="white", markeredgecolor=GRAY, markersize=4.5, zorder=4)
axp.plot(mbar, rbar, "o", color=ORANGE, markersize=6, zorder=5)
axp.plot(u0/(1 - J0), 0, "s", color=GRAY, markersize=4.5, zorder=5, clip_on=False)
axp.set_xlim(-2.2, 1.2); axp.set_ylim(0, 3.6); axp.set_xticks([-2, -1, 0, 1]); axp.set_yticks([0, 1, 2, 3])
axp.set_xlabel(r"mean $m$", labelpad=1); axp.set_ylabel(r"amplitude $r$", labelpad=2)
for sp in ("top", "right"): axp.spines[sp].set_visible(False)
fig.text(0.8625, 0.93, r"planar system", ha="center", va="bottom", fontsize=10)

fig.savefig(os.path.join(OUTDIR, "ring-model-simulation.pdf"), dpi=400)
