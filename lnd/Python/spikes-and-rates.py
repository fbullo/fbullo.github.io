# Python script of the textbook "Lectures on Neural Dynamics",
# by Francesco Bullo, https://fbullo.github.io/lnd

"""The same population of neurons in the two classes of models.
A population of N leaky integrate-and-fire neurons (threshold 1, reset 0, refractory period rho*tau_m) with biases
distributed uniformly on [-1/2, 1/2] receives the common input z(t).
Top: membrane potential of one neuron.  Middle: spike times of 40 neurons.
Bottom: average number of spikes per neuron per second in time bins of 10 ms, and the static function phibar(z(t)).
Output: spikes-and-rates.pdf, written beside this script."""
import os
import numpy as np
import matplotlib.pyplot as plt

plt.rcParams.update({"text.usetex": True, "font.family": "serif", "font.serif": ["Computer Modern Roman"],
                     "text.latex.preamble": r"\usepackage{amsmath,amssymb,amsfonts}",
                     "font.size": 10, "axes.labelsize": 10, "xtick.labelsize": 9, "ytick.labelsize": 9})
BLUE, ORANGE, GRAY = "#006CD4", "#d35000", "#4d4d4d"
OUTDIR = os.path.dirname(os.path.abspath(__file__))
TAUM, RHO, N, DT, T0, T, BIN = 15.0, 0.2, 2000, 0.05, -200.0, 600.0, 10.0      # times in ms
rng = np.random.default_rng(3)
z = lambda t: 1.15 + 0.75*np.sin(2*np.pi*(t - 60)/400)
xi = rng.permutation((np.arange(N) + 0.5)/N - 0.5)
V = rng.random(N); ref = np.zeros(N); one = int(np.argmin(np.abs(xi - 0.12)))
times, who, trace = [], [], []
steps = int(round((T - T0)/DT)); tt = T0 + DT*np.arange(steps)
for t in tt:                                                                  # exact step for the input frozen over DT
    I = z(t) + xi; free = ref <= 0
    V = np.where(free, I + (V - I)*np.exp(-DT/TAUM), 0.0); ref = np.where(free, ref, ref - DT)
    s = np.flatnonzero(V >= 1); V[s] = 0; ref[s] = RHO*TAUM
    times.append(np.full(s.size, t)); who.append(s); trace.append(V[one])
times, who, trace = np.concatenate(times), np.concatenate(who), np.array(trace)

def phi(I):
    out = np.zeros_like(I); m = I > 1; out[m] = 1/(RHO + np.log(I[m]/(I[m] - 1))); return out
b = (np.arange(4000) + 0.5)/4000 - 0.5
fig, ax = plt.subplots(3, 1, figsize=(6.3, 4.0), sharex=True, gridspec_kw={"height_ratios": [1.15, 1.5, 1.5]})
k = tt >= 0; ax[0].plot(tt[k], trace[k], color=BLUE, linewidth=1.1)
ax[0].vlines(times[who == one], 1, 1.8, color=ORANGE, linewidth=1.1)
ax[0].axhline(1, color=GRAY, linewidth=0.7, linestyle="--"); ax[0].set_yticks([0, 1]); ax[0].set_ylim(-0.1, 1.9)
ax[0].set_ylabel("one neuron:\npotential")
ax[0].text(357, 1.44, "prototypical\nintegrate-and-fire neuron", ha="center", va="center", linespacing=1.1)
for r in range(40):
    s = times[who == r]; ax[1].vlines(s, r + 0.6, r + 1.4, color=ORANGE, linewidth=0.8)
ax[1].set_ylim(0, 41); ax[1].set_yticks([1, 20, 40]); ax[1].set_ylabel("40 neurons:\nspike times")
e = np.arange(0, T + BIN/2, BIN); h = np.histogram(times, e)[0]/(N*BIN*1e-3)
ax[2].stairs(h, e, color=ORANGE, linewidth=1.2)
s = np.linspace(0, T, 400); r = np.array([phi(z(v) + b).mean() for v in s])/(TAUM*1e-3)
ax[2].plot(s, r, color=BLUE, linewidth=1.5)
ax[2].text(238, 91, r"spikes counted in 10 ms", color="#cc4d00", ha="left", va="center")
ax[2].text(238, 72, r"function of the input", color=BLUE, ha="left", va="center")
ax[2].set_ylim(0, 100); ax[2].set_ylabel("population:\nspikes/s"); ax[2].set_xlabel("time (ms)", labelpad=1)
for a in ax:
    a.set_xlim(0, T); a.yaxis.set_label_coords(-0.065, 0.5)
    for sp in ("top", "right"): a.spines[sp].set_visible(False)
fig.tight_layout(pad=0.3, h_pad=0.7)
fig.savefig(os.path.join(OUTDIR, "spikes-and-rates.pdf"))
c = (e[:-1] + e[1:])/2; q = np.array([phi(z(v) + b).mean() for v in c])/(TAUM*1e-3)
print("spikes", times.size, "rate max", h.max(), "relative rms difference", np.sqrt(np.mean((h - q)**2))/q.mean())
