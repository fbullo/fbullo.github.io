# Python script of the textbook "Lectures on Neural Dynamics",
# by Francesco Bullo, https://fbullo.github.io/lnd

"""Low-pass filtering by a synapse.  A leaky integrate-and-fire neuron with constant input I = 1.5 emits
periodic spikes.  The synaptic activity S satisfies tau dS/dt = -S + tau_m sum_k delta(t - t_k): each spike
increases S by eps = tau_m/tau, and S decays with time constant tau in between.  Three panels: eps = 1, 0.3, 0.1.
Output: synapse-lowpass.pdf, written beside this script."""
import os
import numpy as np
import matplotlib.pyplot as plt

plt.rcParams.update({"text.usetex": True, "font.family": "serif", "font.serif": ["Computer Modern Roman"],
                     "text.latex.preamble": r"\usepackage{amsmath,amssymb,amsfonts}",
                     "font.size": 10, "axes.labelsize": 10, "xtick.labelsize": 9, "ytick.labelsize": 9})
BLUE, ORANGE, GRAY = "#006CD4", "#d35000", "#4d4d4d"
OUTDIR = os.path.dirname(os.path.abspath(__file__))
RHO, I0, TMAX = 0.2, 1.5, 40.0                    # refractory ratio, input, horizon (time in units of tau_m)
EPS = (1.0, 0.3, 0.1)

rise = np.log(I0/(I0 - 1)); period = RHO + rise   # time to the threshold, time between two spikes
phi = 1/period                                    # spikes per time tau_m
spikes = rise + period*np.arange(int((TMAX - rise)/period) + 1)

def activity(eps):
    """Exact solution with S(0) = 0, as a polyline that contains the jumps."""
    t, s, last, val = [0.0], [0.0], 0.0, 0.0
    for tk in list(spikes) + [TMAX]:
        seg = np.linspace(last, tk, 40)[1:]
        t += list(seg); s += list(val*np.exp(-eps*(seg - last)))
        val = val*np.exp(-eps*(tk - last)); last = tk
        if tk < TMAX:
            val += eps; t.append(tk); s.append(val)
    return np.array(t), np.array(s)

fig, axes = plt.subplots(1, 3, figsize=(6.3, 1.95), sharey=True)
for ax, eps in zip(axes, EPS):
    t, s = activity(eps)
    smax = eps/(1 - np.exp(-eps/phi)); late = t > TMAX - 2*period
    print(f"eps {eps}: formula Smin {smax - eps:.3f} Smax {smax:.3f} | last two periods: min {s[late].min():.3f} max {s[late].max():.3f}")
    ax.axhline(phi, color=GRAY, linewidth=0.8, linestyle="--")
    ax.plot(t, s, color=BLUE, linewidth=1.0)
    ax.vlines(spikes, 1.50, 1.62, color=ORANGE, linewidth=0.7)
    tau = "" if eps == 1 else rf"{1/eps:.2g}\,"
    ax.set_title(rf"$\varepsilon={eps:g}$, that is, $\tau={tau}\tau_{{\mathrm{{m}}}}$", fontsize=10, pad=3)
    ax.set_xlim(0, TMAX); ax.set_ylim(0, 1.64); ax.set_xticks([0, 10, 20, 30, 40]); ax.set_yticks([0, 0.5, 1, 1.5])
    ax.set_xlabel(r"time $t/\tau_{\mathrm{m}}$", labelpad=1)
    for sp in ("top", "right"): ax.spines[sp].set_visible(False)
axes[0].set_ylabel(r"$S(t)$", labelpad=2)
axes[2].text(39.5, phi - 0.09, r"$\phi(I)$", color=GRAY, ha="right", va="top")
fig.tight_layout(pad=0.3, w_pad=1.0)
fig.savefig(os.path.join(OUTDIR, "synapse-lowpass.pdf"))
print("phi", round(phi, 4), "period", round(period, 4), "spikes", len(spikes))
