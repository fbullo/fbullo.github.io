# Python script of the textbook "Lectures on Neural Dynamics",
# by Francesco Bullo, https://fbullo.github.io/lnd

"""Leaky integrate-and-fire neuron with threshold 1, reset 0 and refractory period rho*tau_m.
Left: membrane potential for the constant input I = 1.5.  Right: the activation function phi of one neuron
and its average over a population with biases distributed uniformly on [-1/2, 1/2].
Output: lif-activation.pdf, written beside this script."""
import os
import numpy as np
import matplotlib.pyplot as plt

plt.rcParams.update({"text.usetex": True, "font.family": "serif", "font.serif": ["Computer Modern Roman"],
                     "text.latex.preamble": r"\usepackage{amsmath,amssymb,amsfonts}",
                     "font.size": 10, "axes.labelsize": 10, "xtick.labelsize": 9, "ytick.labelsize": 9})
BLUE, ORANGE, GRAY = "#006CD4", "#d35000", "#4d4d4d"
OUTDIR = os.path.dirname(os.path.abspath(__file__))
RHO, I0, XI = 0.2, 1.5, 0.5

def phi(I):
    I = np.asarray(I, float); out = np.zeros_like(I); m = I > 1
    out[m] = 1/(RHO + np.log(I[m]/(I[m] - 1))); return out

fig, (a0, a1) = plt.subplots(1, 2, figsize=(6.3, 2.2))
T = float(1/phi([I0])[0]); Tup = T - RHO                       # interspike interval, rise time (units of tau_m)
s = np.linspace(0, Tup, 200)
for k in range(4):
    a0.plot(k*T + s, I0*(1 - np.exp(-s)), color=BLUE, linewidth=1.6)
    a0.plot([k*T + Tup]*2, [1, 1.75], color=ORANGE, linewidth=1.3)
    a0.plot([k*T + Tup]*2, [0, 1], color=BLUE, linewidth=0.8, linestyle=":")
    a0.plot([k*T + Tup, (k + 1)*T], [0, 0], color=BLUE, linewidth=1.6)
a0.axhline(1, color=GRAY, linewidth=0.8, linestyle="--")
a0.annotate("", xy=(Tup, 1.42), xytext=(Tup + T, 1.42), arrowprops=dict(arrowstyle="<->", color=GRAY, linewidth=0.8, shrinkA=1, shrinkB=1))
a0.text(Tup + T/2, 1.47, r"$\tau_{\mathrm{m}}/\phi(I)$", color=GRAY, ha="center", va="bottom")
a0.set_xlim(0, 4*T); a0.set_ylim(-0.08, 1.9); a0.set_yticks([0, 1]); a0.set_xticks([0, 1, 2, 3, 4, 5])
a0.set_xlabel(r"time $t/\tau_{\mathrm{m}}$", labelpad=1); a0.set_ylabel(r"$V(t)$", labelpad=1)

I = np.concatenate([np.linspace(0, 1, 50), 1 + np.logspace(-9, np.log10(2.5), 600)])
b = XI*(2*(np.arange(4000) + 0.5)/4000 - 1); z = np.linspace(0, 3.5, 400)
a1.plot(I, phi(I), color=BLUE, linewidth=1.6)
a1.plot(z, [phi(v + b).mean() for v in z], color=ORANGE, linewidth=1.6, linestyle="--")
a1.text(1.55, 0.35, r"average $\bar{\phi}(I)$ over", color="#cc4d00", ha="left", va="center")
a1.text(1.55, 0.10, r"the population", color="#cc4d00", ha="left", va="center")
a1.text(1.75, 1.35, r"one neuron, $\phi(I)$", color=BLUE, ha="right", va="center")
a1.set_xlim(0, 3.5); a1.set_ylim(-0.08, 2.1); a1.set_xticks([0, 1, 2, 3]); a1.set_yticks([0, 1, 2])
a1.set_xlabel(r"input $I$", labelpad=1); a1.set_ylabel(r"spikes per time $\tau_{\mathrm{m}}$", labelpad=3)
for ax in (a0, a1):
    for sp in ("top", "right"): ax.spines[sp].set_visible(False)
fig.tight_layout(pad=0.3, w_pad=2.0)
fig.savefig(os.path.join(OUTDIR, "lif-activation.pdf"))
