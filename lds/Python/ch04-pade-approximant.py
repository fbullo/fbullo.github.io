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

# Define the functions
def exp_func(x):
    return np.exp(x)

def pade_approx(x):
    return (2 + x) / (2 - x)

def pade_approx2(x):
    # second-order Pade approximant: complex poles 3 +- i sqrt(3), no real asymptote
    return (12 + 6*x + x**2) / (12 - 6*x + x**2)

BLUE, ORANGE, BROWN = '#0055A4', '#ff6100', '#d35000'   # gnblue, gnbrown5, gnbrown4

# Generate values over a reasonable range
x = np.linspace(-3.0, 2.5, 1101)
y_exp = exp_func(x)
y_pade = pade_approx(x)
y_pade[np.abs(x - 2) < 0.02] = np.nan   # do not connect the two branches at y=2
y_pade2 = pade_approx2(x)

# Plot the two functions
plt.figure(figsize=(3.02, 1.73))   # printed size in the exercise list

plt.plot(x, y_exp, label=r"$e^y$", linestyle='-', color=BLUE)
plt.plot(x, y_pade, label=r"first-order Pad\'e", linestyle='--', color=ORANGE)
plt.plot(x, y_pade2, label=r"second-order Pad\'e", linestyle='-.', color=BROWN)
plt.axvline(2, color=BROWN, lw=0.8, ls=':')   # vertical asymptote of the first-order approximant

# Highlight vertical asymptotes by limiting the plot range
plt.ylim(-1, 8)
plt.xlim(-3.0, 2.5)

# Labels and legend
plt.xlabel("$y$"); plt.yticks([0, 2, 4, 6, 8])
plt.axhline(0, color='black', lw=0.6)
plt.axvline(0, color='black', lw=0.6)
plt.legend(loc='upper left')

# Save the plot to a PDF file
plt.savefig("ch04-pade-approximant.pdf")

# Close the plot to free memory
plt.close()
