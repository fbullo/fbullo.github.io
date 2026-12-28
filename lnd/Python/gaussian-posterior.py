# Python script of the textbook "Lectures on Neural Dynamics",
# by Francesco Bullo, https://fbullo.github.io/lnd

"""Prior, likelihood and posterior for the scalar model y = x + noise with Gaussian prior and Gaussian noise.
Left: reliable observation.  Right: unreliable observation.
Output: gaussian-posterior.pdf, written beside this script."""
import os
import numpy as np
import matplotlib.pyplot as plt

plt.rcParams.update({"text.usetex": True, "font.family": "serif", "font.serif": ["Computer Modern Roman"],
                     "text.latex.preamble": r"\usepackage{amsmath,amssymb,amsfonts}",
                     "font.size": 10, "axes.labelsize": 10, "xtick.labelsize": 9, "ytick.labelsize": 9})
BLUE, ORANGE, GRAY = "#006CD4", "#d35000", "#4d4d4d"
OUTDIR = os.path.dirname(os.path.abspath(__file__))
S, Y = 1.0, 2.0                                  # prior N(0, S^2), observation Y
N = lambda x, m, s: np.exp(-(x - m)**2/(2*s**2))/np.sqrt(2*np.pi)/s
x = np.linspace(-3.2, 5.2, 841)
fig, axs = plt.subplots(1, 2, figsize=(6.3, 1.95), sharey=True)
for ax, sig in zip(axs, (0.5, 1.5)):
    P = 1/(1/S**2 + 1/sig**2); m = P*Y/sig**2
    ax.plot(x, N(x, 0, S), color=GRAY, linewidth=1.3, linestyle="-.")
    ax.plot(x, N(x, Y, sig), color=ORANGE, linewidth=1.3, linestyle="--")
    ax.fill_between(x, N(x, m, np.sqrt(P)), color=BLUE, alpha=0.15, linewidth=0)
    ax.plot(x, N(x, m, np.sqrt(P)), color=BLUE, linewidth=1.8)
    ax.plot([m, m], [0, N(m, m, np.sqrt(P))], color=BLUE, linewidth=0.8)
    ax.set_xlim(x[0], x[-1]); ax.set_ylim(0, 1.0); ax.set_yticks([])
    ax.set_xticks([0, m, Y]); ax.set_xticklabels([r"$0$", r"$\hat{x}$", r"$y$"])
    ax.set_title(r"$\sigma=%g\,s$" % sig, fontsize=10, pad=3)
    for sp in ("top", "right", "left"): ax.spines[sp].set_visible(False)
    print(sig, "posterior mean", m, "variance", P)
axs[0].text(-1.0, 0.36, "prior", color=GRAY, ha="right"); axs[0].text(2.72, 0.42, "likelihood", color="#cc4d00", ha="left")
axs[0].text(1.25, 0.90, "posterior", color=BLUE, ha="right")
axs[1].text(-1.0, 0.36, "prior", color=GRAY, ha="right"); axs[1].text(3.25, 0.21, "likelihood", color="#cc4d00", ha="left")
axs[1].text(1.05, 0.46, "posterior", color=BLUE, ha="left")
fig.tight_layout(pad=0.3, w_pad=1.5)
fig.savefig(os.path.join(OUTDIR, "gaussian-posterior.pdf"))
