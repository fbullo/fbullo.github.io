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

# Amplitude of the displacement of a washing machine with an unbalanced load
m, b, k, m0, ell = 50, 190, 17800, 0.5, 0.25
def amplitude(rpm):  # in mm
    w = 2 * np.pi * rpm / 60
    return 1000 * m0 * ell * w**2 / np.hypot(k - m * w**2, b * w)
rpm = np.linspace(0, 1300, 5201)

fig, ax = plt.subplots(figsize=(3.2, 1.9))
ax.plot(rpm, amplitude(rpm), color='#0055A4')
for r, dx, dy in ((60, 215, -0.3), (180, 40, -0.2), (1200, -110, 0.9)):
    A = amplitude(r); print(f"{r} rpm: {A:.2f} mm")
    ax.plot(r, A, 'o', color='#d35000', ms=4.5)
    ax.text(r + dx, A + dy, f"{A:.0f} mm" if A > 10 else f"{A:.1f} mm", color='#b04300')
ax.annotate("", (72, 0.35), (268, 0.35), arrowprops=dict(arrowstyle='-', color='#d35000', lw=0.6))
ax.set(xlim=(0, 1300), ylim=(-0.4, 14), xticks=[0, 180, 600, 1200], yticks=[0, 5, 10], xlabel="drum speed (revolutions per minute)",
       title=r"amplitude of $x(t)$ (mm)")
fig.savefig("ch06-washing-machine.pdf")
