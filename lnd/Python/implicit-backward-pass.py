# Python script of the textbook "Lectures on Neural Dynamics",
# by Francesco Bullo, https://fbullo.github.io/lnd

"""Robustness and backward pass of an implicit layer z = tanh(W z + U x + b), y = Wout z, with 20 hidden units.
The matrix W = I - P^{-1} (A^T A + eps I + S - S^T) has random A and S, so that W - I is Hurwitz diagonally
stable with respect to the diagonal matrix P, with margin mu.
Left: for 400 pairs of inputs, the distance between the two hidden states against the distance between the two
inputs, both in the norm weighted by P, and the bound with slope 1/mu.
Right: distance of the solution of the firing-rate model from the hidden state z (blue), and distance of the
solution of the adjoint dynamics dlambda/dt = -lambda + W^T K lambda + g from the solution lambda of the
adjoint equation (orange).  Dashed lines: exponentials with rates min(mu, 1/2) and min(mu, 1).
Output: implicit-backward-pass.pdf, written beside this script."""
import os
import numpy as np
import matplotlib.pyplot as plt
from scipy.integrate import solve_ivp

plt.rcParams.update({"text.usetex": True, "font.family": "serif", "font.serif": ["Computer Modern Roman"],
                     "text.latex.preamble": r"\usepackage{amsmath,amssymb,amsfonts}",
                     "font.size": 10, "axes.labelsize": 10, "xtick.labelsize": 9, "ytick.labelsize": 9})
BLUE, LIGHTBLUE, ORANGE, GRAY, LIGHTGRAY = "#006CD4", "#58b1ff", "#d35000", "#4d4d4d", "#8c8c8c"
OUTDIR = os.path.dirname(os.path.abspath(__file__))

rng = np.random.default_rng(3)
n, d, q, eps = 20, 5, 3, 0.4
A = 0.35*rng.normal(size=(n, n)); S = 0.6*rng.normal(size=(n, n)); p = np.exp(0.5*rng.normal(size=n))
P = np.diag(p); I = np.eye(n)
W = I - np.diag(1/p) @ (A.T @ A + eps*I + S - S.T)
U = rng.normal(size=(n, d)); b = rng.normal(size=n); C = rng.normal(size=(q, n))/np.sqrt(n)
Ph, Pih = np.diag(np.sqrt(p)), np.diag(1/np.sqrt(p))
mu = -np.linalg.eigvalsh(Pih @ (P @ (W - I) + (W - I).T @ P) @ Pih/2).max()   # margin of diagonal stability
normP = lambda v: np.linalg.norm(Ph @ v)

def hidden(x):
    """Hidden state: integration of the firing-rate model, followed by Newton steps."""
    u = U @ x + b
    z = solve_ivp(lambda t, z: -z + np.tanh(W @ z + u), (0, 60), np.zeros(n), method="LSODA", rtol=1e-9, atol=1e-11).y[:, -1]
    for _ in range(20):
        a = W @ z + u
        z = z - np.linalg.solve(I - np.diag(1 - np.tanh(a)**2) @ W, z - np.tanh(a))
    assert np.linalg.norm(z - np.tanh(W @ z + u)) < 1e-12
    return z

du, dz = [], []
for _ in range(400):
    x = 2*rng.normal(size=d); xp = x + 10**rng.uniform(-2, 0.7)*rng.normal(size=d)
    du.append(normP(U @ (x - xp))); dz.append(normP(hidden(x) - hidden(xp)))
du, dz = np.array(du), np.array(dz)
print("margin mu", mu, "largest ratio times mu", (dz/du).max()*mu, "spectral radius of |W|", abs(np.linalg.eigvals(abs(W))).max(),
      "smallest eigenvalue of the symmetric part of I - W", np.linalg.eigvalsh(I - (W + W.T)/2).min())
assert (dz <= du/mu).all()

x = 2*rng.normal(size=d); ytarget = rng.normal(size=q); u = U @ x + b
z = hidden(x); K = np.diag(1 - np.tanh(W @ z + u)**2); g = C.T @ (C @ z - ytarget)      # loss: half the squared distance of y from the target
lam = np.linalg.solve(I - W.T @ K, g)
Tend = 30
fwd = solve_ivp(lambda t, v: -v + np.tanh(W @ v + u), (0, Tend), np.zeros(n), max_step=0.02, rtol=1e-10, atol=1e-13)
adj = solve_ivp(lambda t, v: -v + W.T @ K @ v + g, (0, Tend), np.zeros(n), max_step=0.02, rtol=1e-10, atol=1e-13)
print("largest real part of the eigenvalues of W^T K - I", np.linalg.eigvals(W.T @ K - I).real.max(), "bound", -min(mu, 1))

fig, (ax, bx) = plt.subplots(1, 2, figsize=(6.6, 2.6))
ax.loglog(du, dz, ".", color=BLUE, markersize=3)
r = np.array([du.min()/2, du.max()*2]); ax.loglog(r, r/mu, color=GRAY, linewidth=1.2)
ax.set_xlim(r[0], r[1]); ax.set_xlabel(r"$\|U(x-x')\|_{2,P^{1/2}}$"); ax.set_ylabel(r"$\|z-z'\|_{2,P^{1/2}}$", labelpad=2)
ax.text(0.05, 0.9, r"bound with constant $1/\mu$", color=GRAY, ha="left", va="center", fontsize=9, transform=ax.transAxes)
ef, ea = np.linalg.norm(fwd.y.T - z, axis=1), np.linalg.norm(adj.y.T - lam, axis=1)
bx.semilogy(fwd.t, ef, color=BLUE, linewidth=1.5, label="forward pass"); bx.semilogy(adj.t, ea, color=ORANGE, linewidth=1.5, label="backward pass")
bx.semilogy(fwd.t, ef[0]*np.exp(-min(mu, 0.5)*fwd.t), color=BLUE, linewidth=0.9, linestyle="--")
bx.semilogy(adj.t, ea[0]*np.exp(-min(mu, 1)*adj.t), color=ORANGE, linewidth=0.9, linestyle="--")
bx.set_xlim(0, Tend); bx.set_ylim(1e-9, 30); bx.set_xlabel(r"time $t$"); bx.set_ylabel("distance", labelpad=2)
bx.legend(loc="lower left", fontsize=9, frameon=False, handlelength=1.6)
fig.tight_layout(pad=0.3, w_pad=1.4)
fig.savefig(os.path.join(OUTDIR, "implicit-backward-pass.pdf"))
