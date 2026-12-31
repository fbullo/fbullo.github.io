# Python script of the textbook "Lectures on Neural Dynamics",
# by Francesco Bullo, https://fbullo.github.io/lnd

"""The saturated E-I pair with wEE = 3, wEI = wIE = 4, wII = 1/2, u = (1.2, -1.2) and unit saturation levels.
Left: slow inhibition, tauI = 2 tauE: limit cycle.  Center: fast inhibition, tauI = tauE/2: stable equilibrium point.
Right: the two activities on the limit cycle.  Curves along which one activity is stationary: orange (E), blue (I).
Output: EI-limit-cycle.pdf, written beside this script."""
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

W, u = np.array([[3.0, -4.0], [4.0, -0.5]]), np.array([1.2, -1.2])
xs = np.linalg.solve(np.eye(2) - W, u); sat = lambda z: np.clip(z, 0.0, 1.0)
c1 = lambda r: W[0, 0] - 1 > r*(1 - W[1, 1])
c2 = 0 < u[0] < 4*1 - 2*1; c3 = 0 < 1.5*u[0] - 4*u[1] < 16 - 3
print("equilibrium", xs, " conditions", c1(0.5), c1(2.0), c2, c3)
fig, axes = plt.subplots(1, 3, figsize=(6.6, 2.35), gridspec_kw=dict(width_ratios=[1, 1, 1.25]))
g = np.linspace(0, 1, 201); E, I = np.meshgrid(g, g)
for ax, tauI, title in ((axes[0], 2.0, r"$\tau_{\textup{I}}=2\tau_{\textup{E}}$"), (axes[1], 0.5, r"$\tau_{\textup{I}}=\tau_{\textup{E}}/2$")):
    tau = np.array([1.0, tauI]); f = lambda t, x: (-x + sat(x @ W.T + u))/tau
    FE, FI = -E + sat(3*E - 4*I + 1.2), (-I + sat(4*E - 0.5*I - 1.2))/tauI
    ax.streamplot(E, I, FE, FI, density=0.7, color=LIGHTGRAY, linewidth=0.55, arrowsize=0.6, zorder=1)
    ax.contour(E, I, FE, levels=[0], colors=[ORANGE], linewidths=1.3, zorder=2)
    ax.contour(E, I, FI, levels=[0], colors=[BLUE], linewidths=1.3, zorder=2)
    for x0 in ([0.02, 0.95], xs + [0.06, 0.0]):
        t, x = rk4(f, np.array(x0, float), 60.0, 0.01)
        if tauI == 2: ax.plot(*x[:2500].T, color="black", linewidth=1.0, zorder=3)
        else: ax.plot(*x.T, color="black", linewidth=1.0, zorder=3)
        ax.plot(*x0, "o", color="white", markeredgecolor=GRAY, markersize=3.5, zorder=4)
        if tauI == 2: print("last period: range of xE", x[-2000:, 0].min(), x[-2000:, 0].max()); cyc = x[-2000:]
        else: print("distance at the end", np.linalg.norm(x[-1] - xs))
    ax.plot(*xs, "o", color="white" if tauI == 2 else "black", markeredgecolor="black", markersize=5, zorder=5)
    ax.set_xlim(0, 1); ax.set_ylim(0, 1); ax.set_aspect("equal", "box"); ax.set_xticks([0, 0.5, 1]); ax.set_yticks([0, 0.5, 1])
    ax.set_xlabel(r"$x_{\textup{E}}$", labelpad=1); ax.set_ylabel(r"$x_{\textup{I}}$", labelpad=2); ax.set_title(title, fontsize=10)
ax = axes[2]; s = 0.01*np.arange(len(cyc))
ax.plot(s, cyc[:, 0], color=ORANGE, linewidth=1.5, label=r"$x_{\textup{E}}$"); ax.plot(s, cyc[:, 1], color=BLUE, linewidth=1.5, label=r"$x_{\textup{I}}$")
ax.set_xlim(0, 20); ax.set_ylim(0, 1.25); ax.set_yticks([0, 0.5, 1]); ax.set_xlabel(r"time $t/\tau_{\textup{E}}$", labelpad=1); ax.set_title("limit cycle", fontsize=10)
ax.legend(frameon=False, fontsize=9, ncol=2, loc="upper center", bbox_to_anchor=(0.5, 1.05), handlelength=1.2, columnspacing=1.0)
for ax in axes:
    for q in ("top", "right"): ax.spines[q].set_visible(False)
fig.tight_layout(pad=0.3, w_pad=1.2)
fig.savefig(os.path.join(OUTDIR, "EI-limit-cycle.pdf"))
