# Python script of the textbook "Lectures on Dynamical Systems",
# by Francesco Bullo, https://fbullo.github.io/lds
# Copyright (c) 2023-2026 Francesco Bullo.  MIT License:
# https://opensource.org/license/mit

# Python libraries
import numpy as np; import matplotlib.pyplot as plt
# Figure style of the book. Each figure is saved at its printed size: figsize is in inches
plt.rcParams.update({"text.usetex": True, "font.family": "serif", "font.serif": ["Computer Modern Roman"],
    "font.size": 9, "axes.titlesize": 9, "xtick.labelsize": 8, "ytick.labelsize": 8, "legend.fontsize": 8,
    "lines.linewidth": 1.5, "axes.linewidth": 0.6, "xtick.major.width": 0.6, "ytick.major.width": 0.6,
    "axes.grid": True, "grid.color": "#cccccc", "grid.linewidth": 0.5, "axes.axisbelow": True,
    "legend.framealpha": 1, "legend.edgecolor": "#cccccc", "legend.fancybox": False,
    "patch.linewidth": 0.5, "figure.constrained_layout.use": True})

# Height of a drone, h'' = -kP (h - r) - kD h', from rest at h = 0, with r = 1
kP = 4
t = np.linspace(0, 8, 1001)
responses = {0: 1 - np.cos(2 * t), 4: 1 - (1 + 2 * t) * np.exp(-2 * t)}
colors = {0: '#d35000', 4: '#0055A4'}

fig, (ax, axp) = plt.subplots(1, 2, figsize=(4.64, 1.6), width_ratios=[2.1, 1])
ax.axhline(1, color='#666666', ls='--', lw=0.8)
for kD, h in responses.items():
    ax.plot(t, h, color=colors[kD], label=rf"$k_{{\mathrm{{D}}}}={kD}$")
    p = np.roots([1, kD, kP])
    axp.plot(p.real, p.imag, 'x', color=colors[kD], ms=6, mew=1.6)
ax.set(xlim=(0, 8), ylim=(0, 2.1), xlabel=r"time $t$", yticks=[0, 1, 2], title=r"height $h(t)$")
ax.set_yticklabels(["$0$", "$r$", "$2r$"]); ax.legend(loc='upper right', ncols=2, borderpad=0.3, columnspacing=1)
ax.set_ylim(0, 2.75)
axp.axhline(0, color='k', lw=0.6); axp.axvline(0, color='k', lw=0.6)
axp.set(xlim=(-3, 1), ylim=(-3, 3), xticks=[-2, 0], yticks=[-2, 0, 2], title="closed-loop poles")
axp.annotate("double", (-2, 0), (-2, 0.55), ha='center', fontsize=8, color=colors[4])
fig.savefig("ch08-drone-height.pdf")
