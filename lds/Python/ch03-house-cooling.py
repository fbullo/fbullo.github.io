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

# House without heating, c T' = (Text - T)/r, with rc = 48 hours
rc, Text, T0 = 48, -10, 20
t = np.linspace(0, 160, 401)
T = Text + (T0 - Text) * np.exp(-t / rc)
t0 = rc * np.log((T0 - Text) / (0 - Text))  # time at which T = 0
print(f"The house reaches 0 C after {t0:.1f} hours")

fig, ax = plt.subplots(figsize=(3.2, 1.9))
ax.axhline(Text, color='#666666', ls='--', lw=0.8)
ax.plot(t, T, color='#0055A4')
ax.plot([t0, t0], [-14, 0], ':', color='#d35000', lw=1.2); ax.plot(t0, 0, 'o', color='#d35000', ms=4.5)
ax.text(t0 + 5, 1, rf"{t0:.0f} hours", color='#b04300')
ax.text(3, Text + 0.7, r"$T_{\mathrm{ext}}$")
ax.set(xlim=(0, 160), ylim=(-14, 22), xticks=[0, 48, 96, 144], yticks=[-10, 0, 10, 20], xlabel="time (hours)",
       title=r"temperature $T(t)$ ($^\circ$C)")
fig.savefig("ch03-house-cooling.pdf")
