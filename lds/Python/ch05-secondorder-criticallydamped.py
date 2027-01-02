# Python script of the textbook "Lectures on Dynamical Systems",
# by Francesco Bullo, https://fbullo.github.io/lds
# Copyright (c) 2023-2026 Francesco Bullo.  MIT License:
# https://opensource.org/license/mit

# Python libraries
import matplotlib.pyplot as plt; import numpy as np
# Figure style of the book. Each figure is saved at its printed size: figsize is in inches
plt.rcParams.update({"text.usetex": True, "font.family": "serif", "font.serif": ["Computer Modern Roman"],
    "font.size": 9, "axes.titlesize": 9, "xtick.labelsize": 8, "ytick.labelsize": 8, "legend.fontsize": 8,
    "lines.linewidth": 1.5, "axes.linewidth": 0.6, "xtick.major.width": 0.6, "ytick.major.width": 0.6,
    "axes.grid": True, "grid.color": "#cccccc", "grid.linewidth": 0.5, "axes.axisbelow": True,
    "legend.framealpha": 1, "legend.edgecolor": "#cccccc", "legend.fancybox": False,
    "patch.linewidth": 0.5, "figure.constrained_layout.use": True})

# Different values of 'omegan' and their corresponding colors
omegan_values = [0.01, 0.1, 0.5, 1, 1.5, 2, 5]
colors = ['#471b00', '#662700', '#843200', '#a43e00', '#c24a00', '#e05500', '#ff6100']

# Plot for short time domain (0 to 5)
t_short = np.linspace(0, 5, 100)
plt.figure(figsize=(3.54, 1.5))
for omegan, color in zip(omegan_values, colors):
    plt.plot(t_short, t_short * np.exp(-omegan * t_short), label=f'$\\omega_{{\\mathrm{{n}}}} = {omegan}$', color=color)
plt.xlabel('time $t$')
plt.ylabel(r'$t\,\mathrm{e}^{-\omega_{\mathrm{n}} t}$')
plt.xlim(0, 5); plt.ylim(0, 5)   # the legend is in the second plot
plt.savefig(
    "ch05-secondorder-criticallydamped-shorttime.pdf")

# Plot for long time domain (0 to 200), with the legend of both plots
t_long = np.linspace(0, 200, 500)
plt.figure(figsize=(3.54, 1.5))
for omegan, color in zip(omegan_values, colors):
    plt.plot(t_long, t_long * np.exp(-omegan * t_long), label=f'$\\omega_{{\\mathrm{{n}}}} = {omegan}$', color=color)
plt.xlabel('time $t$')
plt.ylabel(r'$t\,\mathrm{e}^{-\omega_{\mathrm{n}} t}$')
plt.xlim(0, 200); plt.ylim(0, 200); plt.legend(loc='upper right', ncol=2, columnspacing=1, handlelength=1.5)
plt.savefig(
    "ch05-secondorder-criticallydamped-longtime.pdf")
