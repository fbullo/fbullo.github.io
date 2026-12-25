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

# Bounce test of a car, m x'' + b x' + k x = 0, from rest at x = -x0
m, k = 400, 26500
t = np.linspace(0, 3, 3001)

fig, ax = plt.subplots(figsize=(3.2, 1.9))
ax.axhline(0, color='k', lw=0.6)
for b, c, name in ((1950, '#0055A4', "good"), (1950 / 5, '#d35000', "worn")):
    s = b / (2 * m); w = np.sqrt(k / m - s**2)
    x = -np.exp(-s * t) * (np.cos(w * t) + s / w * np.sin(w * t))
    i = x.argmax(); print(f"b = {b}: rebound {x[i]:.3f}")
    ax.plot(t, x, color=c, label=rf"{name}, ${100 * x[i]:.0f}\%$"); ax.plot(t[i], x[i], 'o', color=c, ms=4.5)
ax.set(xlim=(0, 3), ylim=(-1.6, 1.1), yticks=[-1, 0, 1], xlabel="time (s)", title=r"displacement $x(t)/x_0$")
ax.legend(loc='lower right', ncols=2, title="shock absorbers, first rebound", title_fontsize=8, borderpad=0.3, columnspacing=1)
fig.savefig("ch02-bounce-test.pdf")
