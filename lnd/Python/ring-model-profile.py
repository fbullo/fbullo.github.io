# Python script of the textbook "Lectures on Neural Dynamics",
# by Francesco Bullo, https://fbullo.github.io/lnd

"""The ring model with the cosine kernel w(theta) = J0 + J1 cos(theta) and rectified linear units.
Left: neurons on a ring and the synapses that leave one neuron (orange: excitatory, blue: inhibitory).
Center: the kernel.  Right: an equilibrium profile, the firing rates and a rotated copy.
Output: ring-model-profile.pdf, written beside this script."""
import os
import numpy as np
import matplotlib.pyplot as plt
from scipy.optimize import brentq

plt.rcParams.update({"text.usetex": True, "font.family": "serif", "font.serif": ["Computer Modern Roman"],
                     "text.latex.preamble": r"\usepackage{amsmath,amssymb,amsfonts}",
                     "font.size": 10, "axes.labelsize": 10, "xtick.labelsize": 9, "ytick.labelsize": 9})
BLUE, LIGHTBLUE, ORANGE, GRAY, LIGHTGRAY = "#006CD4", "#58b1ff", "#d35000", "#4d4d4d", "#666666"
OUTDIR = os.path.dirname(os.path.abspath(__file__))
J0, J1, u0 = -6.0, 8.0, 1.0
w = lambda s: J0 + J1*np.cos(s)

# equilibrium profile m + r cos(theta - psi): half-width theta_c, amplitude r, mean m
thc = brentq(lambda a: J1/(2*np.pi)*(a - 0.5*np.sin(2*a)) - 1.0, 1e-6, np.pi - 1e-6)
r = u0/(-np.cos(thc) - J0/np.pi*(np.sin(thc) - thc*np.cos(thc))); m = -r*np.cos(thc)
print(f"theta_c = {thc:.4f}, r = {r:.4f}, m = {m:.4f}")

fig = plt.figure(figsize=(6.3, 2.25))
ax0 = fig.add_axes([-0.01, 0.0, 0.31, 1.0]); ax1 = fig.add_axes([0.355, 0.21, 0.27, 0.70]); ax2 = fig.add_axes([0.715, 0.21, 0.275, 0.70])

# Left: ring of N neurons, synapses from the neuron at angle 0 (top)
N = 24; ang = 2*np.pi*np.arange(N)/N
px, py = np.sin(ang), np.cos(ang)
for j in range(1, N):
    wj = w(ang[j]); col = ORANGE if wj > 0 else BLUE
    lw = 1.6 if wj > 0 else 0.3 + 0.075*abs(wj)
    # the synapse ends at the neuron with an arrowhead (excitatory) or a bar (inhibitory), as in the network drawings
    d = np.array([px[j] - px[0], py[j] - py[0]]); d /= np.linalg.norm(d); e = np.array([px[j], py[j]]) - 0.095*d
    ax0.plot([px[0], e[0]], [py[0], e[1]], color=col, linewidth=lw, alpha=0.9, zorder=1, solid_capstyle="butt")
    if wj > 0:
        n = np.array([-d[1], d[0]]); b = e - 0.09*d
        ax0.fill(*np.array([e + 0.025*d, b + 0.05*n, b - 0.05*n]).T, color=col, linewidth=0, zorder=2)
    else:
        n = 0.055*np.array([-d[1], d[0]])
        ax0.plot([e[0] - n[0], e[0] + n[0]], [e[1] - n[1], e[1] + n[1]], color=col, linewidth=1.1, zorder=2)
ax0.plot(px, py, "o", color="white", markeredgecolor=GRAY, markersize=6, zorder=3)
ax0.plot(px[0], py[0], "o", color=GRAY, markersize=6, zorder=4)
arc = np.linspace(0.0, 0.9, 40)
ax0.plot(1.22*np.sin(arc), 1.22*np.cos(arc), color="black", linewidth=0.8)
ax0.annotate("", xy=(1.22*np.sin(0.95), 1.22*np.cos(0.95)), xytext=(1.22*np.sin(0.85), 1.22*np.cos(0.85)),
             arrowprops=dict(arrowstyle="-|>", color="black", linewidth=0.8))
ax0.text(1.33*np.sin(0.45), 1.33*np.cos(0.45), r"$\theta$", ha="left", va="bottom")
ax0.set_xlim(-1.2, 1.46); ax0.set_ylim(-1.2, 1.46); ax0.set_aspect("equal"); ax0.axis("off")

th = np.linspace(-np.pi, np.pi, 721)
ticks = [-np.pi, -np.pi/2, 0, np.pi/2, np.pi]; labels = [r"$-\pi$", r"$-\frac{\pi}{2}$", r"$0$", r"$\frac{\pi}{2}$", r"$\pi$"]
def style(ax):
    for sp in ("top", "right"): ax.spines[sp].set_visible(False)
    ax.set_xticks(ticks); ax.set_xticklabels(labels); ax.set_xlim(-np.pi, np.pi); ax.set_xlabel(r"angle $\theta$", labelpad=1)
    ax.axhline(0, color=LIGHTGRAY, linewidth=0.6, zorder=0)

# Center: the kernel, excitatory part in orange and inhibitory part in blue
wv = w(th)
ax1.plot(th, np.where(wv >= 0, wv, np.nan), color=ORANGE, linewidth=1.6)
ax1.plot(th, np.where(wv <= 0, wv, np.nan), color=BLUE, linewidth=1.6)
style(ax1); ax1.set_ylim(-15.5, 3.5); ax1.set_yticks([-14, -6, 0, 2])
ax1.set_title(r"kernel $w(\theta)=J_0+J_1\cos(\theta)$", fontsize=10, pad=4)

# Right: equilibrium profile (thin), firing rates (thick), and a rotated copy (dashed)
for psi, ls in ((0.0, "-"), (1.8, "--")):
    xb = m + r*np.cos(th - psi)
    ax2.plot(th, xb, color=BLUE, linewidth=0.9, linestyle=ls)
    ax2.plot(th, np.maximum(xb, 0), color=ORANGE, linewidth=1.9, linestyle=ls)
style(ax2); ax2.set_ylim(-3.4, 1.75); ax2.set_yticks([-3, -2, -1, 0, 1])
ax2.set_title(r"profile $\bar{x}$ and rates $\phi(\bar{x})$", fontsize=10, pad=4)

fig.savefig(os.path.join(OUTDIR, "ring-model-profile.pdf"))
