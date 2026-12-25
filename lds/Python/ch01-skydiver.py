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

# Velocity of a skydiver, m v' = m g - c v^2, from rest
m, g, c = 80, 9.81, 0.25
vs = np.sqrt(m * g / c)
v = lambda t: vs * np.tanh(g * t / vs)
t = np.linspace(0, 20, 401)

fig, ax = plt.subplots(figsize=(3.2, 1.9))
ax.axhline(vs, color='#666666', ls='--', lw=0.8)
ax.plot(t, v(t), color='#0055A4')
for s in (0, 4, 10.5):
    print(f"t = {s}: v = {v(s):.1f}, v/v* = {v(s) / vs:.3f}, drag/weight = {(v(s) / vs)**2:.3f}")
    ax.plot(s, v(s), 'o', color='#d35000', ms=4.5, clip_on=False, zorder=5)
ax.text(19.6, vs + 3, r"$v^*\approx56$ m/s", ha='right', bbox=dict(fc='w', ec='none', pad=1))
ax.set(xlim=(0, 20), ylim=(0, 72), xticks=[0, 4, 10.5, 15, 20], yticks=[0, 20, 40, 60], xlabel="time (s)", title=r"velocity $v(t)$ (m/s)")
ax.text(10.9, v(10.5) - 9, r"$95\%$ of $v^*$", color='#b04300')
ax.set_xticklabels(["0", "4", "10.5", "15", "20"])
fig.savefig("ch01-skydiver.pdf")
