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

# Solution of x'' + (a+b) x' + a b x = 0 with x(0) = 1 and x'(0) = 0
a, b = 1, 3
c1, c2 = b / (b - a), -a / (b - a)  # from c1 + c2 = 1 and -a c1 - b c2 = 0
t = np.linspace(0, 5, 401)

fig, ax = plt.subplots(figsize=(3.2, 1.9))
ax.axhline(0, color='k', lw=0.6)
ax.plot(t, c1 * np.exp(-a * t) + c2 * np.exp(-b * t), color='#0a2240', lw=2, label=r"$x(t)$")
ax.plot(t, c1 * np.exp(-a * t), '--', color='#0055A4', label=r"$c_1\mathrm{e}^{-at}$")
ax.plot(t, c2 * np.exp(-b * t), '--', color='#d35000', label=r"$c_2\mathrm{e}^{-bt}$")
ax.set(xlim=(0, 5), ylim=(-0.6, 1.6), yticks=[-0.5, 0, 0.5, 1, 1.5], xlabel=r"time $t$", title=r"$a=1$, $b=3$, $x(0)=1$, $\dot{x}(0)=0$")
ax.legend(loc='upper right', borderpad=0.3)
fig.savefig("ch04-two-exponentials.pdf")
