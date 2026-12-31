# Python script of the textbook "Lectures on Neural Dynamics",
# by Francesco Bullo, https://fbullo.github.io/lnd

"""Two solutions of the firing-rate model with W = [[0, -w], [w, 0]], w^2 = 20, unit dissipation and rectified linear units.
Left: the switching input u(t) of the proof.  Right: distance between two solutions with this input and with a constant input.
Output: EI-not-contracting.pdf, written beside this script."""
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

w, T = np.sqrt(20.0), 12.0
W, relu = np.array([[0.0, -w], [w, 0.0]]), lambda z: np.maximum(z, 0.0)
P1 = np.array([[1.0, -w], [0.0, 1.0]]); P2 = np.array([[1.0, 0.0], [w, 1.0]]); Mat = np.exp(-2)*P2 @ P1
lam, vec = np.linalg.eig(Mat); j = np.abs(lam).argmax(); v0 = np.real(vec[:, j]); v0 /= np.linalg.norm(v0)
sgn = lambda k: np.array([1.0, -1.0]) if k % 2 == 0 else np.array([-1.0, 1.0])
def flow(u, x0, steps=2000):
    """Integrate over each unit interval separately, so that no step contains a switching time."""
    out = [np.array(x0, float)[None]]
    for k in range(int(T)): out.append(rk4(lambda t, x: u(k, t, x), out[-1][-1], 1.0, 1.0/steps)[1][1:])
    return np.concatenate(out)
v = flow(lambda k, t, x: -x + np.diag((sgn(k) > 0).astype(float)) @ W @ x, v0)
rho = 1.05*np.abs(v @ W.T).max(); eps = 1.0/rho                 # scale: the sign of the argument is s(t) for |rho s| = 1
# joint state (x, z): the input is u = s - W x, and z is a second solution with the same input
def joint(k, t, q): x, z = q[:2], q[2:]; u = sgn(k) - W @ x; return np.concatenate([-x + relu(W @ x + u), -z + relu(W @ z + u)])
q = flow(joint, np.concatenate([np.zeros(2), eps*v0])); t = np.linspace(0, T, len(q))
s = np.array([sgn(min(int(a + 1e-9), int(T) - 1)) for a in t]); u = s - q[:, :2] @ W.T
d = np.linalg.norm(q[:, 2:] - q[:, :2], axis=1)/np.linalg.norm(eps*v0)
uc = np.array([1.0, 0.5]); h = flow(lambda k, t, y: np.concatenate([-y[:2] + relu(W @ y[:2] + uc), -y[2:] + relu(W @ y[2:] + uc)]), np.concatenate([np.zeros(2), eps*v0]))
dc = np.linalg.norm(h[:, 2:] - h[:, :2], axis=1)/np.linalg.norm(eps*v0)
print("|lambda|", abs(lam[j]), "|lambda|^6", abs(lam[j])**6, "ratio at T", d[-1], "constant input", dc[-1], "max|u|", np.abs(u).max())
fig, axes = plt.subplots(1, 2, figsize=(6.3, 2.3))
ax = axes[0]; ax.plot(t, u[:, 0], color=ORANGE, linewidth=1.3, label=r"$u_{\textup{E}}$"); ax.plot(t, u[:, 1], color=BLUE, linewidth=1.3, label=r"$u_{\textup{I}}$")
ax.set_ylabel(r"input"); ax.set_ylim(-5, 7); ax.legend(frameon=False, fontsize=9, ncol=2, loc="upper center")
ax = axes[1]; ax.semilogy(t, d, color="black", linewidth=1.5); ax.semilogy(t, dc, "--", color=GRAY, linewidth=1.3)
ax.set_ylabel(r"$\|x(t)-z(t)\|_2/\|x(0)-z(0)\|_2$"); ax.set_ylim(1e-6, 1e4); ax.set_yticks([1e-6, 1e-3, 1, 1e3])
ax.text(3.0, 4e2, "switching input", ha="center"); ax.text(4.2, 1e-4, "constant input", color=GRAY, ha="center")
for ax in axes:
    ax.set_xlabel(r"time $t$"); ax.set_xlim(0, T); ax.set_xticks([0, 4, 8, 12])
    for r in ("top", "right"): ax.spines[r].set_visible(False)
fig.tight_layout(pad=0.3, w_pad=1.2)
fig.savefig(os.path.join(OUTDIR, "EI-not-contracting.pdf"))
