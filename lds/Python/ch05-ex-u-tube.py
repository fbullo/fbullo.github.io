# Python script of the textbook "Lectures on Dynamical Systems",
# by Francesco Bullo, https://fbullo.github.io/lds
# Copyright (c) 2023-2026 Francesco Bullo.  MIT License:
# https://opensource.org/license/mit

# Python libraries
import numpy as np; import matplotlib.pyplot as plt; from scipy.integrate import solve_ivp
# Figure style of the book. Each figure is saved at its printed size: figsize is in inches
plt.rcParams.update({"text.usetex": True, "font.family": "serif", "font.serif": ["Computer Modern Roman"],
    "font.size": 9, "axes.titlesize": 9, "xtick.labelsize": 8, "ytick.labelsize": 8, "legend.fontsize": 8,
    "lines.linewidth": 1.5, "axes.linewidth": 0.6, "xtick.major.width": 0.6, "ytick.major.width": 0.6,
    "axes.grid": True, "grid.color": "#cccccc", "grid.linewidth": 0.5, "axes.axisbelow": True,
    "legend.framealpha": 1, "legend.edgecolor": "#cccccc", "legend.fancybox": False,
    "patch.linewidth": 0.5, "figure.constrained_layout.use": True})

# Free motion of a liquid column in a U-tube (Exercise "Free motion of a
# liquid column in a U-tube", Chapter 5; TA Ch5 Problem 4 and final A
# problem 3, Fall 2026): x'' + (b/m) x' + (2g/L) x = 0 with m = 0.2 kg,
# L = 0.8 m, g = 10 m/s^2, so omega_n = 5 rad/s for every b.
# Left: the poles for b = 1.2 N s/m (-3 +- 4i) and for the critical value
# b = 2 N s/m (-5, double), on the circle |s| = omega_n.  Right: the free
# responses from x(0) = 10 mm, x'(0) = 0, simulated with solve_ivp.
m, L, g = 0.2, 0.8, 10.0
blue, orange, gray = '#0055A4', '#a43e00', '#555555'
cases = [(1.2, blue, '-', r'$b=1.2$ N\,s/m'),
         (2.0, orange, '--', r'$b=2.0$ N\,s/m (critical)')]

# The draft prints this figure at 1.65 times this size
fig, (axp, axr) = plt.subplots(1, 2, figsize=(5.15, 1.95),
                               gridspec_kw={'width_ratios': [1, 1.7]})

# poles and the circle |s| = 5
th = np.linspace(np.pi / 2, 3 * np.pi / 2, 200)
axp.plot(5 * np.cos(th), 5 * np.sin(th), color=gray, ls=':', lw=1)
axp.axhline(0, color='black', lw=0.6)
axp.axvline(0, color='black', lw=0.6)
for b, color, _, _ in cases:
    p = np.roots([1, b / m, 2 * g / L])
    axp.plot(p.real, p.imag, 'x', color=color, ms=6, mew=1.5)
axp.text(-3.4, 4.5, r'$-3+4\mathrm{i}$', color=blue, ha='right', va='bottom')
axp.text(-3.4, -4.5, r'$-3-4\mathrm{i}$', color=blue, ha='right', va='top')
axp.text(-4.4, 0.45, '$-5$,\ndouble', color=orange, ha='left', va='bottom')
axp.text(-3.9, -2.4, r'$|s|=5$', color=gray, ha='left', va='center')
axp.set_xlim(-7, 1.5)
axp.set_ylim(-6, 6)
axp.set_xticks([-5, -3, 0])
axp.set_yticks([-4, 0, 4])
axp.set_aspect('equal')
axp.grid(False)
axp.set_xlabel(r'$\mathrm{Re}(s)$')
axp.set_ylabel(r'$\mathrm{Im}(s)$')

# free responses, in mm
t = np.linspace(0, 2, 801)
for b, color, ls, label in cases:
    sol = solve_ivp(lambda tt, z: [z[1], -(b / m) * z[1] - (2 * g / L) * z[0]],
                    [0, 2], [10.0, 0.0], t_eval=t, rtol=1e-10, atol=1e-12)
    axr.plot(sol.t, sol.y[0], color=color, ls=ls, label=label)
tmin = np.pi / 4
xmin = -10 * np.exp(-3 * np.pi / 4)
axr.axhline(0, color='black', lw=0.6)
axr.plot([tmin, tmin], [0, xmin], color=gray, ls=':', lw=1)
axr.plot(tmin, xmin, 'o', color=blue, ms=4)
axr.annotate(r'first minimum at $t=\pi/4$', xy=(tmin, xmin), xytext=(0.85, -3.3),
             arrowprops=dict(arrowstyle='->', color=gray, lw=0.8), color='black')
axr.set_xlim(0, 2)
axr.set_ylim(-4.5, 11)
axr.set_xlabel(r'time $t$ (s)')
axr.set_ylabel(r'$x(t)$ (mm)')
axr.legend(loc='upper right')

fig.savefig("ch05-ex-u-tube.pdf")
