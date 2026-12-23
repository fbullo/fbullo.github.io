# Python script of the textbook "Lectures on Dynamical Systems",
# by Francesco Bullo, https://fbullo.github.io/lds
# Copyright (c) 2023-2026 Francesco Bullo.  MIT License:
# https://opensource.org/license/mit

# Height of a bouncing ball, released at rest from h0 = 1 m, with the coefficient of restitution e = 0.8
import numpy as np; import matplotlib.pyplot as plt
# Figure style of the book. Each figure is saved at its printed size: figsize is in inches
plt.rcParams.update({"text.usetex": True, "font.family": "serif", "font.serif": ["Computer Modern Roman"],
    "font.size": 9, "axes.titlesize": 9, "xtick.labelsize": 8, "ytick.labelsize": 8, "legend.fontsize": 8,
    "lines.linewidth": 1.5, "axes.linewidth": 0.6, "xtick.major.width": 0.6, "ytick.major.width": 0.6,
    "axes.grid": True, "grid.color": "#cccccc", "grid.linewidth": 0.5, "axes.axisbelow": True,
    "legend.framealpha": 1, "legend.edgecolor": "#cccccc", "legend.fancybox": False,
    "patch.linewidth": 0.5, "figure.constrained_layout.use": True})

g, h0, e = 9.81, 1.0, 0.8
t0 = np.sqrt(2 * h0 / g)                  # time of the first impact
s0 = g * t0                               # speed at the first impact
T = t0 * (1 + e) / (1 - e)                # the ball rests on the floor from the time T on

t = np.linspace(0, 5, 20001)
h = np.zeros_like(t)
first = t < t0
h[first] = h0 - g * t[first]**2 / 2      # the fall from rest
start, k = t0, 1
while 2 * e**k * s0 / g > 1e-5:          # the flight after the k-th bounce, while it lasts longer than 10 microseconds
    s = e**k * s0; dur = 2 * s / g
    flight = (t >= start) & (t < start + dur)
    h[flight] = s * (t[flight] - start) - g * (t[flight] - start)**2 / 2
    start, k = start + dur, k + 1

fig, ax = plt.subplots(figsize=(3.88, 1.9))
ax.plot(t, h, color='#0055A4')
ax.axvline(T, color='#666666', linestyle='--', lw=0.8)
ax.text(T + 0.06, 0.85, r'$T\approx4.06$', color='#333333')
ax.set(xlabel='time $t$ (s)', ylabel='height $h$ (m)', xlim=(0, 5), ylim=(0, 1.05))
fig.savefig('ch02-ex-bouncing-ball.pdf')
