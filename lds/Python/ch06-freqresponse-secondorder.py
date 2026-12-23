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
import control as ctrl

# Part 1: Magnitude Frequency Response for Second Order System

# Natural frequency (normalized plot)
natural_frequency = 1.0
frequency_ratios = np.linspace(0, 3, 500)

damping_ratios = [
    0.01,
    0.15,
    0.3,
    0.6,
    1/np.sqrt(2),
    (1/np.sqrt(2) + 1)/2,
    1.0,
    1.5,
    3.0,
    10.0
]

# Colors (10 entries for 10 damping ratios): browns for the underdamped
# systems (zeta < 1), black for zeta = 1, blues for the overdamped systems
# (zeta > 1); in each family, the shade lightens as zeta increases
colors = [
    '#662700',
    '#843200',
    '#a43e00',
    '#c24a00',
    '#e05500',
    '#ff6100',
    'black',
    '#0055A4',
    '#006CD4',
    '#0085ff',
]

# Plot frequency response for each damping ratio
fig, ax = plt.subplots(figsize=(3.22, 1.93))
for idx, zeta in enumerate(damping_ratios):
    frequency_response = 1 / np.sqrt(
        (1 - frequency_ratios**2)**2 + (2 * zeta * frequency_ratios)**2
    )
    # dashed line for zeta = 1
    line_style = '--' if np.isclose(zeta, 1.0) else '-'
    ax.plot(
        frequency_ratios,
        frequency_response,
        line_style,
        label=rf'$\zeta = {zeta:.2g}$',
        color=colors[idx]
    )

# Plot formatting
ax.set_xlabel(r'frequency ratio $\omega/\omega_n$')
ax.set_ylabel(r'magnitude $|G(\mathrm{i}\omega)|$')
ax.legend(loc='upper right', ncol=2, handlelength=1.5, columnspacing=1, labelspacing=0.3)
ax.set_xlim(0, 3)
ax.set_ylim(0, 5)

# Thin arrow across the curves at omega/omega_n = 0.75, where they are
# spread out and ordered by zeta, with its label next to the tail
arrow_color = '#4d4d4d'
ax.annotate(
    '', xy=(0.75, 0.0), xytext=(0.75, 2.6),
    arrowprops=dict(arrowstyle='-|>', color=arrow_color, lw=0.8,
                    shrinkA=0, shrinkB=0)
)
ax.text(
    0.7, 2.65,
    'increasing\n' r'$\zeta$',
    ha="right", va="center", color=arrow_color
)

# --- Resonance markers -----------------------------------
for idx, zeta in enumerate(damping_ratios):
    if 0 <= zeta < 1/np.sqrt(2):
        omega_r = natural_frequency * np.sqrt(1 - 2*zeta**2)
        M_r = 1 / (2 * zeta * np.sqrt(1 - zeta**2))

        ax.plot(
            omega_r / natural_frequency,
            M_r,
            'o',
            color=colors[idx],
            markersize=4,
            markeredgecolor='black',
            markeredgewidth=0.5
        )
# ----------------------------------------------------------

# Vertical line at omega/omega_n = 1
ax.axvline(x=1, color='#666666', linestyle='--', lw=0.8)

fig.savefig('ch06-freqresponse-secondorder.pdf')
plt.close(fig)

# Part 2: Bode Plot for Second Order System with Varying Zeta

omegan = 1.0

# Frequency grid for Bode plot
omega = np.logspace(-1, 1, 500)  # 0.1 to 10 rad/s

fig, (mag_ax, phase_ax) = plt.subplots(2, 1, figsize=(3.22, 3.74), sharex=True)

for idx, zeta in enumerate(damping_ratios):
    sys = ctrl.TransferFunction([omegan**2], [1, 2 * zeta * omegan, omegan**2])
    mag, phase, _ = ctrl.frequency_response(sys, omega)
    # magnitude in dB
    mag_db = 20 * np.log10(mag)
    # dashed line for zeta = 1, as in the magnitude response above
    line_style = '--' if np.isclose(zeta, 1.0) else '-'
    mag_ax.semilogx(omega, mag_db, line_style,
                    label=rf'$\zeta = {zeta:.2g}$',
                    color=colors[idx])
    phase_ax.semilogx(omega, phase * (180 / np.pi), line_style,
                      color=colors[idx])

# Thin arrows at omega = 0.3: at low frequency, the curves are ordered by zeta
for ax_, (top, bottom), (y, va) in ((mag_ax, (8, -20), (8, 'bottom')),
                                    (phase_ax, (3, -88), (-98, 'top'))):
    ax_.annotate('', xy=(0.3, bottom), xytext=(0.3, top),
                 arrowprops=dict(arrowstyle='-|>', color=arrow_color, lw=0.8,
                                 shrinkA=0, shrinkB=0))
    ax_.text(0.28, y, 'increasing\n' r'$\zeta$', ha='right', va=va,
             color=arrow_color)

# Magnitude subplot formatting
mag_ax.set_ylabel(r'magnitude (dB)')
mag_ax.set_ylim(-55, 40)
mag_ax.set_yticks([-40, -20, 0, 20, 40])

# Phase subplot formatting
phase_ax.set_xlabel(r'frequency $\omega$ (rad/s)')
phase_ax.set_ylabel(r'phase (deg)')
phase_ax.set_xlim(0.1, 10)
phase_ax.set_ylim(-190, 10)
phase_ax.set_yticks([-180, -135, -90, -45, 0])
fig.align_ylabels()

# Legend above the two panels, in three rows read from left to right
handles, labels = mag_ax.get_legend_handles_labels()
order = [0, 4, 8, 1, 5, 9, 2, 6, 3, 7]
fig.legend([handles[i] for i in order], [labels[i] for i in order],
           loc='outside upper center', ncol=4, borderaxespad=0,
           frameon=False, handlelength=1.5, columnspacing=1)
plt.savefig('ch06-freqresponse-secondorder-bode.pdf')
plt.close(fig)
