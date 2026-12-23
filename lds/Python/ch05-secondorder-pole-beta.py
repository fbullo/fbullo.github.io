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
from matplotlib.patches import FancyArrowPatch

# Set up parameters for the plot
zeta = 0.7
omega_n = 1  # Natural frequency

# The plane fills the figure: one unit of the plane is 2.25/2.30 in on both axes
fig = plt.figure(figsize=(2.59, 2.25), layout='none')
ax = fig.add_axes([0, 0, 1, 1])
ax.set_xlim(-1.31, -1.31 + 2.30 * 2.59 / 2.25)
ax.set_ylim(-1.12, 1.18)
ax.axis('off')

# Axes of the complex plane, with arrowheads
ax.plot([-1.31, 1.29], [0, 0], color='black', lw=1)
ax.plot([0, 0], [-1.12, 1.13], color="black", lw=1)
ax.plot(1.29, 0, ">k", ms=5, clip_on=False)
ax.plot(0, 1.13, "^k", ms=5, clip_on=False)

# Dashed semicircle
theta = np.linspace(np.pi / 2, 3 * np.pi / 2, 100)
x = np.cos(theta)
y = np.sin(theta)
ax.plot(x, y, 'k--', lw=0.5)

# Pole position
pole_real = -zeta * omega_n
pole_imag = np.sqrt(1 - zeta**2) * omega_n
ax.plot(pole_real, pole_imag, 'x', color='#0055A4', markersize=7, markeredgewidth=1.8)
ax.plot(pole_real, -pole_imag, 'x', color='#0055A4', markersize=7, markeredgewidth=1.8)


# Small tick marks
tick_length = 0.05  # Reduced tick length

# Tick at +i omega_n
ax.plot([0, tick_length], [omega_n, omega_n], color='black', lw=0.8)
ax.text(0.1, omega_n, r'$+\mathrm{i} \omega_{\mathrm{n}}$', va='center', ha='left')

# Tick at +i omega_d
ax.plot([0, tick_length], [pole_imag, pole_imag], color='black', lw=0.8)
ax.text(0.1, pole_imag, r'$+\mathrm{i} \omega_{\mathrm{d}} = +\mathrm{i}\omega_{\mathrm{n}}\sqrt{1-\zeta^2}$', va='center', ha='left')

# Tick at -zeta * omega_n on the real axis
ax.plot([pole_real, pole_real], [0, -tick_length], color='black', lw=0.8)
ax.text(pole_real, -0.075, r'$-\zeta \omega_{\mathrm{n}}$', va='top', ha='center')

# Tick at -omega_n (negative real number)
ax.plot([-omega_n, -omega_n], [0, -tick_length], color='black', lw=0.8)
ax.text(-omega_n, -0.02, r'$-\omega_{\mathrm{n}}$', va='top', ha='right')

# Tick at -i omega_n
ax.plot([0, tick_length], [-omega_n, -omega_n], color='black', lw=0.8)
ax.text(0.1, -omega_n, r'$-\mathrm{i} \omega_{\mathrm{n}}$', va='center', ha='left')


# Dashed lines connecting axes to the pole
# Vertical dashed line from the real axis to +i omega_d
ax.plot([pole_real, pole_real], [0, pole_imag], 'k--', lw=0.5)

# Horizontal dashed line from the imaginary axis to the pole
ax.plot([0, pole_real], [pole_imag, pole_imag], 'k--', lw=0.5)

# Arc with clockwise arrow at radius = 0.6 from the origin to the pole
arc_radius = 0.6
arc_theta = np.linspace(np.pi, np.arctan2(pole_imag, pole_real), 100)
arc_x = arc_radius * np.cos(arc_theta)
arc_y = arc_radius * np.sin(arc_theta)
ax.plot(arc_x, arc_y, 'k--', lw=0.5)

# Add an arrow to the arc to indicate clockwise direction
arrow = FancyArrowPatch(
    posA=(arc_radius * np.cos(arc_theta[-1]+0.15), arc_radius * np.sin(arc_theta[-1]+0.15)),
    posB=(arc_radius * np.cos(arc_theta[-1]+0.075), arc_radius * np.sin(arc_theta[-1]+0.075)),
    color="black",
    arrowstyle='-|>',
    mutation_scale=7,
)
ax.add_patch(arrow)

# Dashed line segment from the origin to the pole
ax.plot([0, pole_real], [0, pole_imag], 'k--', lw=0.5)

# Label inside the arc, just above the real axis, on a white box over the dashed segment
ax.text(-0.03, 0.1, r'$\arccos(\zeta)$', ha='right', va='center',
        bbox=dict(facecolor='white', edgecolor='none', pad=1))

fig.savefig("ch05-secondorder-pole-beta.pdf")
plt.close(fig)
