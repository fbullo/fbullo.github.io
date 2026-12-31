# Python script of the textbook "Lectures on Neural Dynamics",
# by Francesco Bullo, https://fbullo.github.io/lnd

"""The E-I loop with a transmission delay.  Left: critical delay as a function of the loop gain g.
Right: excitatory activity for g = 4 and for delays smaller than, equal to and larger than the critical delay.
Output: EI-delay.pdf, written beside this script."""
import os
import numpy as np
import matplotlib.pyplot as plt

plt.rcParams.update({"text.usetex": True, "font.family": "serif", "font.serif": ["Computer Modern Roman"],
                     "text.latex.preamble": r"\usepackage{amsmath,amssymb,amsfonts}",
                     "font.size": 10, "axes.labelsize": 10, "xtick.labelsize": 9, "ytick.labelsize": 9})
BLUE, LIGHTBLUE, ORANGE, GRAY, LIGHTGRAY = "#006CD4", "#58b1ff", "#d35000", "#4d4d4d", "#8c8c8c"
OUTDIR = os.path.dirname(os.path.abspath(__file__))

crit = lambda g: np.arctan(1/np.sqrt(g - 1))/np.sqrt(g - 1)
def simulate(g, delay, T=30.0, m=400):
    """Heun method with step delay/m; wEI = wIE = sqrt(g) and constant initial history (1, 0)."""
    h, w = delay/m, np.sqrt(g); n = int(T/h); x = np.empty((n + m + 1, 2)); x[:m+1] = [1.0, 0.0]
    for k in range(m, n + m):
        d0, d1 = x[k-m], x[k-m+1]
        f0 = -x[k] + w*np.array([-d0[1], d0[0]]); f1 = -(x[k] + h*f0) + w*np.array([-d1[1], d1[0]])
        x[k+1] = x[k] + h/2*(f0 + f1)
    return h*np.arange(n + 1), x[m:, 0]
fig, axes = plt.subplots(1, 2, figsize=(6.3, 2.4), gridspec_kw=dict(width_ratios=[1, 1.5]))
ax = axes[0]; g = np.linspace(1.0005, 10, 3000)
ax.fill_between(g, crit(g), 2, color="#ffd9bf", linewidth=0); G = np.concatenate([[0.0], g]); ax.fill_between(G, 0, np.concatenate([[2.0], np.minimum(crit(g), 2)]), color="#cfe6ff", linewidth=0); ax.plot(g, crit(g), color=GRAY, linewidth=1.3)
ax.text(5.6, 1.1, "unstable", ha="center"); ax.text(1.55, 0.12, "stable", ha="center")
ax.set_xlim(0, 10); ax.set_ylim(0, 2); ax.set_xticks([0, 1, 4, 10]); ax.set_yticks([0, 1, 2])
ax.set_xlabel(r"loop gain $g$"); ax.set_ylabel(r"delay $\Delta t/\tau$")
ax = axes[1]
for r, col, y in ((0.7, BLUE, None), (1.0, GRAY, None), (1.15, ORANGE, None)):
    t, x = simulate(4.0, r*crit(4.0)); ax.plot(t, x, color=col, linewidth=1.3 if r != 1 else 1.0, label=rf"${"" if r == 1 else f"{r:g}"}\,\Delta t_{{\textup{{c}}}}$")
    z = np.where((x[:-1] < 0) & (x[1:] >= 0))[0]; e = lambda a, b: np.abs(x[(t >= a) & (t < b)]).max()
    print("delay ratio", r, "peaks", e(5, 10), e(25, 30), "period", np.diff(t[z])[-3:].mean(), "theory at critical", 2*np.pi/np.sqrt(3))
    axes[0].plot(4, r*crit(4.0), "o", color=col, markersize=4, zorder=5)
ax.set_xlim(0, 20); ax.set_ylim(-3.4, 5); ax.set_xticks([0, 5, 10, 15, 20]); ax.set_yticks([-3, 0, 3]); ax.set_xlabel(r"time $t/\tau$"); ax.set_ylabel(r"$x_{\textup{E}}(t)$", labelpad=1)
ax.legend(frameon=False, fontsize=9, ncol=3, loc="upper center", handlelength=1.3, columnspacing=1.2)
for ax in axes:
    for q in ("top", "right"): ax.spines[q].set_visible(False)
fig.tight_layout(pad=0.3, w_pad=1.2)
fig.savefig(os.path.join(OUTDIR, "EI-delay.pdf"))
