# Python script of the textbook "Lectures on Neural Dynamics",
# by Francesco Bullo, https://fbullo.github.io/lnd

"""Network of integrate-and-fire neurons with slow synapses that solves a sparse coding problem.
Left: spikes of the six neurons.  Neurons 2 and 5 represent the two dictionary elements in the signal.  Right: average number of spikes per time tau_m, compared with the output of the
Hopfield network and with its limit.  Output: spiking-sparse-coding.pdf, written beside this script."""
import os
import numpy as np
import matplotlib.pyplot as plt

plt.rcParams.update({"text.usetex": True, "font.family": "serif", "font.serif": ["Computer Modern Roman"],
                     "text.latex.preamble": r"\usepackage{amsmath,amssymb,amsfonts}",
                     "font.size": 10, "axes.labelsize": 10, "xtick.labelsize": 9, "ytick.labelsize": 9})
BLUE, ORANGE, GRAY = "#006CD4", "#d35000", "#4d4d4d"
OUTDIR = os.path.dirname(os.path.abspath(__file__))
rng = np.random.default_rng(14); M, N, LAM, EPS, RATIO, TEND = 4, 6, 0.1, 0.05, 0.05, 12.0   # RATIO = tau_m/tau
Psi = rng.normal(size=(M, N)); Psi /= np.linalg.norm(Psi, axis=0)
sig = 1.0*Psi[:, 1] + 0.6*Psi[:, 4]
Q = Psi.T @ Psi + EPS*np.eye(N); W = np.eye(N) - Q; u = Psi.T @ sig - LAM
relu = lambda x: np.maximum(x, 0)

dt = 2e-4; K = int(TEND/dt); xs, V, xh = u.copy(), np.zeros(N), u.copy(); H = np.zeros((K + 1, N)); H[0] = relu(xh); spikes = []
for k in range(K):                                               # time in units of tau
    V = np.maximum(V + dt/RATIO*xs, 0); fire = V >= 1; V = np.where(fire, V - 1, V)
    xs = xs + dt*(-xs + u) + RATIO*(W @ fire); xh = xh + dt*(-xh + W @ relu(xh) + u); H[k + 1] = relu(xh)
    spikes += [((k + 1)*dt, i) for i in np.nonzero(fire)[0]]
x = u.copy()
for _ in range(400000): x = x + 0.02*(-x + W @ relu(x) + u)
ystar = relu(x); spikes = np.array(spikes); t = np.arange(K + 1)*dt
fig, ax = plt.subplots(1, 2, figsize=(6.3, 2.2)); active = [i for i in range(N) if ystar[i] > 1e-6]
col = {i: c for i, c in zip(active, (BLUE, ORANGE, "#1b7837"))}
for i in range(N):
    s = spikes[spikes[:, 1] == i, 0]; ax[0].vlines(s, i + 0.65, i + 1.35, color=col.get(i, GRAY), linewidth=0.5)
ax[0].set_yticks(range(1, N + 1)); ax[0].set_ylabel("neuron", labelpad=2)
win = 1.0; g = np.arange(win, TEND + 1e-9, 0.05)
for i in range(N):
    s = spikes[spikes[:, 1] == i, 0]; rate = np.array([RATIO*np.sum((s > q - win) & (s <= q))/win for q in g])
    ax[1].plot(g, rate, color=col.get(i, GRAY), linewidth=0.9)
    ax[1].plot(t[::50], H[::50, i], color="black", linewidth=1.0, linestyle=(0, (4, 2)))
for i in active: ax[1].plot([TEND], [ystar[i]], "o", color=col[i], markersize=4, clip_on=False, zorder=5)
ax[1].set_ylabel("spikes per time $\\tau_{\\mathrm{m}}$", labelpad=2)
for a in ax:
    a.set_xlim(0, TEND); a.set_xlabel(r"time $t/\tau$", labelpad=1)
    for sp in ("top", "right"): a.spines[sp].set_visible(False)
last = np.array([RATIO*np.sum((spikes[:, 1] == i) & (spikes[:, 0] > TEND - 6))/6 for i in range(N)])
print("y* =", ystar.round(4), "\nrates", last.round(4), "\nhopf ", H[-1].round(4), "mu", np.linalg.eigvalsh(Q)[0], "rank", np.linalg.matrix_rank(Psi), "spikes", len(spikes))
fig.tight_layout(pad=0.3, w_pad=1.5); fig.savefig(os.path.join(OUTDIR, "spiking-sparse-coding.pdf"))
