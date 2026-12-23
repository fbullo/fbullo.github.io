# Python script of the textbook "Lectures on Dynamical Systems",
# by Francesco Bullo, https://fbullo.github.io/lds
# Copyright (c) 2023-2026 Francesco Bullo.  MIT License:
# https://opensource.org/license/mit

import numpy as np
from scipy.integrate import solve_ivp
import matplotlib.pyplot as plt
# Figure style of the book. Each figure is saved at its printed size: figsize is in inches
plt.rcParams.update({"text.usetex": True, "font.family": "serif", "font.serif": ["Computer Modern Roman"],
    "font.size": 9, "axes.titlesize": 9, "xtick.labelsize": 8, "ytick.labelsize": 8, "legend.fontsize": 8,
    "lines.linewidth": 1.5, "axes.linewidth": 0.6, "xtick.major.width": 0.6, "ytick.major.width": 0.6,
    "axes.grid": True, "grid.color": "#cccccc", "grid.linewidth": 0.5, "axes.axisbelow": True,
    "legend.framealpha": 1, "legend.edgecolor": "#cccccc", "legend.fancybox": False,
    "patch.linewidth": 0.5, "figure.constrained_layout.use": True})

# System parameters
m1, m2 = 1.0, 1.0  # Identical masses
k1, k2 = 5.0, 5.0  # Identical spring constants
kcoupling = 0.25  # Weak coupling spring

# Differential equations
def equations(t, y):
    x1, x2, v1, v2 = y
    dx1dt = v1
    dx2dt = v2
    dv1dt = (-k1 * x1 + kcoupling * (x2 - x1)) / m1
    dv2dt = (-k2 * x2 + kcoupling * (x1 - x2)) / m2
    return [dx1dt, dx2dt, dv1dt, dv2dt]

# Initial conditions: x1(0)=1, x2(0)=0, v1(0)=0, v2(0)=0
initial_conditions = [1.0, 0.0, 0.0, 0.0]

# Time points
t = np.linspace(0, 200, 50000)

# Solve ODE
solution = solve_ivp(equations, (t[0], t[-1]), initial_conditions, t_eval=t, rtol=1e-8, atol=1e-10)

# Plot results. The oscillations are dense: thin curves, and the names of the curves above the plot
fig = plt.figure(figsize=(3.02, 1.50))
# dark blue and light orange: their lightness differs by more than 3:1, so the
# two curves differ by more than hue
plt.plot(t, solution.y[0], label=r'$x_1(t)$', color='#003c76', linewidth=0.4)
plt.plot(t, solution.y[1], label=r'$x_2(t)$', color='#e8740d', linewidth=0.4)
plt.xlabel('time $t$'); plt.ylabel('positions'); plt.xlim([0,200])
legend = fig.legend(loc='outside upper center', ncol=2, handlelength=1.5, borderpad=0, borderaxespad=0, frameon=False)
for handle in legend.get_lines():
    handle.set_linewidth(1.5)

# Save the plot to a PDF file
plt.savefig('ch06-ex-coupled-oscillators.pdf')
