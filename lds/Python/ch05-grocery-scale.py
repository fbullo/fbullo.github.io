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

# Reading of a grocery scale, m x'' + b x' + k x = m g, from rest at x = 0
m, b, k = 1, 4, 100
p = np.roots([m, b, k])[0]; sigma, w = -p.real, abs(p.imag)  # poles -sigma +- i w
t = np.linspace(0, 3.5, 7001)
y = m * (1 - np.exp(-sigma * t) * (np.cos(w * t) + sigma / w * np.sin(w * t)))  # reading k x / g, in kg
tp, yp = t[y.argmax()], y.max()
ts = t[np.abs(y - m) > 0.01 * m][-1]  # the error stays below 1% after ts
print(f"poles {p:.2f}, peak {yp:.2f} kg at {tp:.2f} s, within 1% after {ts:.1f} s")

fig, ax = plt.subplots(figsize=(3.2, 1.9))
envelope = m * np.exp(-sigma * t) * np.hypot(1, sigma / w)
for s in (1, -1):
    ax.plot(t, m + s * envelope, '--', color='#666666', lw=0.8)
ax.plot(t, y, color='#0055A4')
ax.plot(tp, yp, 'o', color='#d35000', ms=4.5); ax.text(tp + 0.12, yp + 0.03, rf"{yp:.2f} kg", color='#b04300')
ax.plot([ts, ts], [0, m], ':', color='#d35000', lw=1.2); ax.text(ts + 0.06, 0.1, rf"{ts:.1f} s", color='#b04300')
ax.set(xlim=(0, 3.5), ylim=(0, 2.1), yticks=[0, 1, 2], xlabel="time (s)", title="reading of the scale (kg)")
fig.savefig("ch05-grocery-scale.pdf")
