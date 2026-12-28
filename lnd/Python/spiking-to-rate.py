# Python script of the textbook "Lectures on Neural Dynamics",
# by Francesco Bullo, https://fbullo.github.io/lnd

"""Network of one excitatory and one inhibitory population of leaky integrate-and-fire neurons with slow synapses,
compared with the firing-rate model for the two populations.
Left: spikes of 30 neurons of each population.  Center: N = 1000 neurons per population and tau_m/tau = 0.05.
Right: N = 20 and tau_m/tau = 0.4.  Output: spiking-to-rate.pdf, written beside this script."""
import os
import numpy as np
import matplotlib.pyplot as plt
from scipy.integrate import solve_ivp

plt.rcParams.update({"text.usetex": True, "font.family": "serif", "font.serif": ["Computer Modern Roman"],
                     "text.latex.preamble": r"\usepackage{amsmath,amssymb,amsfonts}",
                     "font.size": 10, "axes.labelsize": 10, "xtick.labelsize": 9, "ytick.labelsize": 9})
BLUE, ORANGE, GRAY = "#006CD4", "#d35000", "#4d4d4d"
OUTDIR = os.path.dirname(os.path.abspath(__file__))
RHO, XI = 0.2, 0.5                                             # refractory period / tau_m, half-width of the biases
W = np.array([[1.6, -2.0], [2.0, -0.6]]); U = np.array([1.5, 0.6])
TEND = 6.0                                                     # horizon, in units of the synaptic time constant tau

def phi(I):
    I = np.asarray(I, float); out = np.zeros_like(I); m = I > 1
    out[m] = 1/(RHO + np.log(I[m]/(I[m] - 1))); return out
b = XI*(2*(np.arange(4000) + 0.5)/4000 - 1)
grid = np.linspace(-15, 15, 6001); table = np.array([phi(g + b).mean() for g in grid])
rate = solve_ivp(lambda t, x: -x + np.interp(W @ x + U, grid, table), (0, TEND), [0, 0], max_step=0.01, dense_output=True)

def spiking(eps, N, seed, dt=0.01):
    """Exact integration between grid times; dt is in units of tau_m, eps = tau_m/tau."""
    rng = np.random.default_rng(seed); xi = rng.uniform(-XI, XI, (2, N))
    V = rng.uniform(0, 1, (2, N)); ref = np.zeros((2, N)); S = np.zeros(2)
    K = int(round(TEND/eps/dt)); out = np.zeros((K + 1, 2)); spikes = []
    for k in range(K):
        I = (W @ S + U)[:, None] + xi
        hold = np.minimum(ref, dt); Vn = I + (V - I)*np.exp(-(dt - hold)); ref = ref - hold
        fire = Vn >= 1
        late = np.where(fire, np.log(np.maximum((I - 1)/np.where(fire, I - Vn, 1.0), 1e-300)), 0.0)
        V = np.where(fire, 0.0, Vn); ref = np.where(fire, np.maximum(RHO - late, 0.0), ref)
        S = S*np.exp(-dt*eps) + eps*fire.mean(axis=1); out[k + 1] = S
        if N >= 30:
            p, a = np.nonzero(fire[:, :30]); spikes += [((k + 1)*dt*eps, 30*(1 - i) + j) for i, j in zip(p, a)]
    return np.arange(K + 1)*dt*eps, out, np.array(spikes)

fig, ax = plt.subplots(1, 3, figsize=(6.3, 2.2), gridspec_kw={"width_ratios": [1, 1, 1]})
t, S, sp = spiking(0.05, 1000, 1)
e = sp[:, 1] >= 30
ax[0].plot(sp[e, 0], sp[e, 1], ".", color=ORANGE, markersize=1.1, rasterized=False)
ax[0].plot(sp[~e, 0], sp[~e, 1], ".", color=BLUE, markersize=1.1)
ax[0].set_ylim(-1, 60); ax[0].set_yticks([15, 45]); ax[0].set_yticklabels(["I", "E"]); ax[0].tick_params(axis="y", length=0)
ax[0].set_title("spikes", fontsize=10, pad=4)
for k, (eps, N, seed) in enumerate([(0.05, 1000, 1), (0.4, 20, 3)]):
    if k: t, S, _ = spiking(eps, N, seed)
    x = rate.sol(t).T; a = ax[k + 1]
    for i, c in enumerate((ORANGE, BLUE)):
        a.plot(t, S[:, i], color=c, linewidth=0.8); a.plot(t, x[:, i], color="black", linewidth=1.1, linestyle=(0, (4, 2)))
    a.set_ylim(0, 1.05); a.set_yticks([0, 0.5, 1]); a.set_title(r"$N=%d$, $\varepsilon=%g$" % (N, eps), fontsize=10, pad=4)
    print(N, eps, "largest difference", np.abs(S - x).max())
ax[1].text(1.55, 0.86, r"$S_{\mathrm{E}}$", color="#cc4d00"); ax[1].text(2.6, 0.30, r"$S_{\mathrm{I}}$", color=BLUE)
for a in ax:
    a.set_xlim(0, TEND); a.set_xticks([0, 2, 4, 6]); a.set_xlabel(r"time $t/\tau$", labelpad=1)
    for s in ("top", "right"): a.spines[s].set_visible(False)
fig.tight_layout(pad=0.3, w_pad=1.2)
fig.savefig(os.path.join(OUTDIR, "spiking-to-rate.pdf"))
