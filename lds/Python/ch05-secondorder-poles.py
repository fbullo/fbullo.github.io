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

# Values of zeta
zeta_values = [0.0, 0.05, 0.1, 0.2, 0.4, 0.5, 0.8, 1.0, 1.1, 1.5, 2.0]
omega_n = 1


def draw_poles(ax, zeta, s=1):
    """Complex plane with the dashed semicircle of radius omega_n and the two poles for damping ratio zeta.
    Every line width and marker size is multiplied by s: s=1 draws a panel 3 in wide."""
    # Set up the complex plane with a square aspect ratio
    ax.axhline(0, color='black', lw=1*s);     ax.axvline(0, color='black', lw=1*s)
    ax.plot(1, 0, ">k", ms=6*s, transform=ax.get_yaxis_transform(), clip_on=False)
    ax.plot(0, 1, "^k", ms=6*s, transform=ax.get_xaxis_transform(), clip_on=False)
    ax.set_xlim(-2.7, 0.3);  ax.set_ylim(-1.5, 1.5)
    ax.set_aspect('equal');   ax.set_xticks([]);   ax.set_yticks([]);   ax.grid(False)
    for spine in ax.spines.values():
        spine.set_visible(False)

    # Dashed semicircle
    theta = np.linspace(np.pi / 2, 3 * np.pi / 2, 100)
    ax.plot(np.cos(theta), np.sin(theta), 'k--', lw=0.5*s)

    # Plot poles based on the value of zeta
    if zeta <= 1:
        pole_real = -zeta
        pole_imag = np.sqrt(1 - zeta**2)
        poles = [(pole_real, pole_imag), (pole_real, -pole_imag)]
    else:
        poles = [(-zeta - np.sqrt(zeta**2 - 1), 0), (-zeta + np.sqrt(zeta**2 - 1), 0)]
    for real, imag in poles:
        ax.plot(real, imag, 'x', color='#0055A4', markersize=10*s, markeredgewidth=3*s)

    if 0 < zeta < 1:
        # Horizontal lines from each pole to the vertical axis (x=0) with same color and style as semicircle
        ax.hlines(y=[pole_imag, -pole_imag], xmin=pole_real, xmax=0, colors='black', linestyles='dashed', lw=0.5*s)
        # Vertical line connecting the two poles
        ax.vlines(x=pole_real, ymin=-pole_imag, ymax=pole_imag, colors='black', linestyles='dashed', lw=0.5*s)


# One figure for each zeta value. Table 5.2 prints them 0.78 in wide and Figure 5.14 0.77 in tall:
# they have no text, so they keep the drawing of 3 in, cropped to the plane
for zeta in zeta_values:
    with plt.rc_context({"font.size": 10}):   # the padding of the original drawing
        fig = plt.figure(figsize=(3, 3), layout='tight')
        ax = fig.add_subplot()
        draw_poles(ax, zeta)
        tag = f"{zeta:.2f}".replace(".", "p")
        fig.savefig(f"ch05-secondorder-pole-zeta-{tag}.pdf", bbox_inches='tight')
        plt.close(fig)

# One figure with seven panels, printed at the full width (Figure 5.8: the poles as a function of zeta).
# Each panel prints about 0.85 in wide: s = 0.3 gives the lines of the single panels in Table 5.2
cases = [(0.0, "undamped"), (0.2, "underdamped"), (0.5, "underdamped"), (0.8, "underdamped"),
         (1.0, "critically damped"), (1.1, "overdamped"), (1.5, "overdamped")]
fig, axs = plt.subplots(1, 7, figsize=(6.38, 1.25))
fig.get_layout_engine().set(wspace=0.06)
for ax, (zeta, name) in zip(axs, cases):
    draw_poles(ax, zeta, s=0.3)
    ax.set_title(f"$\\zeta={zeta:g}$\n{name}", fontsize=8)
fig.savefig("ch05-secondorder-poles.pdf")
plt.close(fig)
