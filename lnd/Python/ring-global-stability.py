# Python script of the textbook "Lectures on Neural Dynamics",
# by Francesco Bullo, https://fbullo.github.io/lnd

"""The ring model with w = -4 + 1.2 cos(theta), rectified linear units and the input u0 = 2 + cos(theta): two initial
profiles, 256 neurons.  Left and center: x(theta, t).  Right: maximum distance from the equilibrium profile, with the bound
C exp(-ct), c = 0.4.
Output: ring-global-stability.pdf, written beside this script."""
import os
import numpy as np
import matplotlib.pyplot as plt

plt.rcParams.update({"text.usetex": True, "font.family": "serif", "font.serif": ["Computer Modern Roman"],
                     "text.latex.preamble": r"\usepackage{amsmath,amssymb,amsfonts}",
                     "font.size": 10, "axes.labelsize": 10, "xtick.labelsize": 9, "ytick.labelsize": 9})
BLUE, LIGHTBLUE, ORANGE, GRAY, LIGHTGRAY = "#006CD4", "#58b1ff", "#d35000", "#4d4d4d", "#8c8c8c"
OUTDIR = os.path.dirname(os.path.abspath(__file__))

def rk4(f, x0, T, dt):
    """Runge-Kutta method of order 4 with a constant step; returns the times and the solution."""
    n = int(round(T/dt)); x = np.empty((n + 1,) + np.shape(x0)); x[0] = x0
    for k in range(n):
        t, y = k*dt, x[k]
        k1 = f(t, y); k2 = f(t + dt/2, y + dt/2*k1); k3 = f(t + dt/2, y + dt/2*k2); k4 = f(t + dt, y + dt*k3)
        x[k+1] = y + dt/6*(k1 + 2*k2 + 2*k3 + k4)
    return dt*np.arange(n + 1), x

N, J0, J1 = 256, -4.0, 1.2
th = -np.pi + 2*np.pi*np.arange(N)/N; relu = lambda z: np.maximum(z, 0.0); u0 = 2 + np.cos(th)
M = (J0 + J1*np.cos(th[:, None] - th[None, :]))/N
f = lambda t, x: -x + M @ relu(x) + u0
xbar = rk4(f, np.zeros(N), 60.0, 0.05)[1][-1]
c, C = min(1 - J1/2, 0.5), 1 + 2*np.sqrt(J0**2 + J1**2/2)
print("residual", np.abs(f(0, xbar)).max(), " c", c, " C", C)
starts = [3*np.cos(th - 2.5), 2*np.sin(2*th) - 1.0]
sol = [rk4(f, x0, 14.0, 0.02) for x0 in starts]
fig, axes = plt.subplots(1, 3, figsize=(6.6, 2.35), gridspec_kw=dict(width_ratios=[1, 1, 1.15]), layout="constrained")
for ax, (t, x), title in zip(axes, sol, (r"first initial profile", r"second initial profile")):
    k = t <= 6
    im = ax.imshow(x[k].T, origin="lower", aspect="auto", extent=[0, 6, -np.pi, np.pi], cmap="Blues", vmin=-4, vmax=3, interpolation="nearest")
    ax.set_yticks([-np.pi, 0, np.pi], [r"$-\pi$", r"$0$", r"$\pi$"]); ax.set_xticks([0, 3, 6]); ax.set_xlabel(r"time $t/\tau$"); ax.set_title(title, fontsize=10)
axes[0].set_ylabel(r"angle $\theta$", labelpad=-2); axes[1].set_yticklabels([])
fig.colorbar(im, ax=axes[1], fraction=0.07, pad=0.03, ticks=[-4, 0, 3])
ax = axes[2]; ax.semilogy(t, C*np.exp(-c*t), "--", color=GRAY, linewidth=1.1); ax.text(7.6, 1.1, r"$C\,\mathrm{e}^{-ct}$", color=GRAY)
for (t, x), col in zip(sol, (BLUE, ORANGE)):
    d = np.abs(x - xbar).max(1); ax.semilogy(t, d/d[0], color=col, linewidth=1.5)
    print("bound holds", (d <= C*np.exp(-c*t)*d[0] + 1e-9).all(), "max ratio", (d/d[0]).max(), "range", x.min(), x.max(), "active", (xbar > 0).mean())
ax.set_xlim(0, 14); ax.set_ylim(1e-4, 30); ax.set_xlabel(r"time $t/\tau$"); ax.set_title(r"distance from $\bar{x}$", fontsize=10)
for q in ("top", "right"): ax.spines[q].set_visible(False)
fig.savefig(os.path.join(OUTDIR, "ring-global-stability.pdf"))
