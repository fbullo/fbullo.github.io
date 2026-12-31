# Python script of the textbook "Lectures on Neural Dynamics",
# by Francesco Bullo, https://fbullo.github.io/lnd

"""Convergence of the Hopfield model and of the firing-rate model with W = [[0, 8], [-1, 0]], D = I, tanh and u = 0.
Left: distance from the equilibrium point, with the bound C exp(-ct) for the Hopfield model, c = 1/2.
Right: the two Lyapunov functions, with the bound exp(-2ct).
Output: stability-theorems-rate.pdf, written beside this script."""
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

W, u, p, c = np.array([[0.0, 8.0], [-1.0, 0.0]]), np.zeros(2), np.array([1.0, 8.0]), 0.5
S = (W - np.eye(2)).T @ np.diag(p); S = S + S.T
assert np.allclose(S, -2*np.diag(p))                                   # diagonal stability with margin mu = 1
C = 1 + 2*np.linalg.norm(W, 2)*np.sqrt(p.max()/p.min())
psi, T, dt = lambda z: np.log(np.cosh(z)), 10.0, 0.002
fH = lambda t, x: -x + W @ np.tanh(x) + u
fF = lambda t, x: -x + np.tanh(W @ x + u)
xH, xF = rk4(fH, np.zeros(2), 80.0, 0.01)[1][-1], rk4(fF, np.zeros(2), 80.0, 0.01)[1][-1]
t, x = rk4(fH, xH + np.array([0.2, 0.2]), T, dt)
t, y = rk4(fF, xF + np.array([0.2, 0.2]), T, dt)
VH = (psi(x) - psi(xH) - np.tanh(xH)*(x - xH)) @ p
b, a = y @ W.T + u, np.arctanh(y)
VF = (psi(b) - psi(a) - y*(b - a)) @ p
dH, dF = np.linalg.norm(x - xH, axis=1), np.linalg.norm(y - xF, axis=1)
print("equilibria", xH, xF, " C", C, " max ratio", (dH/dH[0]).max(), (dF/dF[0]).max())
print("bounds hold:", (dH <= C*np.exp(-c*t)*dH[0] + 1e-9).all(), (VH <= np.exp(-2*c*t)*VH[0] + 1e-9).all(), (VF <= np.exp(-2*c*t)*VF[0] + 1e-9).all())

fig, axes = plt.subplots(1, 2, figsize=(6.3, 2.5))
ax = axes[0]
ax.semilogy(t, C*np.exp(-c*t), "--", color=GRAY, linewidth=1.1); ax.text(5.6, 6.0, r"$C\,\mathrm{e}^{-ct}$", color=GRAY)
ax.semilogy(t, dH/dH[0], color=BLUE, linewidth=1.5); ax.semilogy(t, dF/dF[0], color=ORANGE, linewidth=1.5)
ax.set_ylabel(r"$\|x(t)-x^\star\|_2/\|x(0)-x^\star\|_2$"); ax.set_ylim(1e-4, 150)
ax = axes[1]
ax.semilogy(t, np.exp(-2*c*t), "--", color=GRAY, linewidth=1.1); ax.text(5.6, 1.2e-2, r"$\mathrm{e}^{-2ct}$", color=GRAY)
ax.semilogy(t, VH/VH[0], color=BLUE, linewidth=1.5, label="Hopfield"); ax.semilogy(t, VF/VF[0], color=ORANGE, linewidth=1.5, label="firing-rate")
ax.set_ylabel(r"$V(x(t))/V(x(0))$"); ax.set_ylim(1e-8, 8); ax.legend(frameon=False, fontsize=9, loc="lower left")
for ax in axes:
    ax.set_xlabel(r"time $t$"); ax.set_xlim(0, T)
    for s in ("top", "right"): ax.spines[s].set_visible(False)
fig.tight_layout(pad=0.3, w_pad=1.2)
fig.savefig(os.path.join(OUTDIR, "stability-theorems-rate.pdf"))
