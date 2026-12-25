# Python script of the textbook "Lectures on Dynamical Systems",
# by Francesco Bullo, https://fbullo.github.io/lds
# Copyright (c) 2023-2026 Francesco Bullo.  MIT License:
# https://opensource.org/license/mit

# The saturation function sat(y): equal to y for -1 <= y <= 1, and to -1 or +1 outside this interval
import numpy as np; import matplotlib.pyplot as plt
# Figure style of the book. Each figure is saved at its printed size: figsize is in inches
plt.rcParams.update({"text.usetex": True, "font.family": "serif", "font.serif": ["Computer Modern Roman"],
    "font.size": 9, "axes.titlesize": 9, "xtick.labelsize": 8, "ytick.labelsize": 8, "legend.fontsize": 8,
    "lines.linewidth": 1.5, "axes.linewidth": 0.6, "xtick.major.width": 0.6, "ytick.major.width": 0.6,
    "axes.grid": True, "grid.color": "#cccccc", "grid.linewidth": 0.5, "axes.axisbelow": True,
    "legend.framealpha": 1, "legend.edgecolor": "#cccccc", "legend.fancybox": False,
    "patch.linewidth": 0.5, "figure.constrained_layout.use": True})

y = np.linspace(-3, 3, 601)
fig, ax = plt.subplots(figsize=(2.91, 1.62))
ax.plot(y, np.clip(y, -1, 1), color='#0055A4')
ax.set(xlabel='$y$', ylabel=r'$\mathrm{sat}(y)$', xlim=(-3, 3), ylim=(-1.5, 1.5),
       xticks=[-3, -1, 0, 1, 3], yticks=[-1, 0, 1], aspect='equal')
fig.savefig('ch01-saturation.pdf')
