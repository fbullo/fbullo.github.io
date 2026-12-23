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

# Part 1: Frequency response plot for first-order system

# Define the time constants and the range of frequencies
time_constants = [0.1, .3, .6, 1, 3, 6, 10]
frequencies = np.linspace(0, 10, 1500)
colors = ['#471b00', '#662700', '#843200', '#a43e00', '#c24a00', '#e05500', '#ff6100']

# Plot frequency response for each time constant
fig, ax = plt.subplots(figsize=(3.22, 1.93))
for idx, tau in enumerate(time_constants):
    frequency_response = 1 / np.sqrt(1 + frequencies**2 * tau**2)
    ax.plot(frequencies, frequency_response, label=f'$\\tau$ = {tau}', color=colors[idx])

# Plot formatting
ax.set_xlabel(r'input frequency $\omega$ (rad/s)')
ax.set_ylabel(r'magnitude $|G(\mathrm{i}\omega)|$')
ax.set_xlim(0, 8); ax.set_ylim(0, 1.25); ax.set_yticks([0, 0.5, 1])

# Thin arrow across the curves at omega = 1, where they are ordered by tau, with its label next to the tail
arrow_color = '#4d4d4d'
ax.annotate('', xy=(1, 0.03), xytext=(1, 1.15),
            arrowprops=dict(arrowstyle='-|>', color=arrow_color, lw=0.8, shrinkA=0, shrinkB=0))
ax.text(1.12, 1.15, r'increasing $\tau$', ha='left', va='center', color=arrow_color)

# Legend above the axes, in two rows read from left to right
handles, labels = ax.get_legend_handles_labels()
order = [0, 4, 1, 5, 2, 6, 3]
fig.legend([handles[i] for i in order], [labels[i] for i in order], loc='outside upper center', ncol=4,
           borderaxespad=0, frameon=False, handlelength=1.5, columnspacing=1)

# Save the plot to a PDF file
plt.savefig('ch06-freqresponse-firstorder.pdf')
plt.close(fig)

# Part 2, the forced responses of Figure 6.3, is in ch06-freqresponse-firstorder-forced.py (2026-12-08)

# Part 3: Bode plot for a first-order system

# Define the time constant
tau = 1

# Create the transfer function of the first-order system
sys = ctrl.TransferFunction([1], [tau, 1])

# Bode plot: magnitude in dB and phase in degrees, from 0.1 to 10 rad/s
mag, phase, omega = ctrl.frequency_response(sys, np.logspace(-1, 1, 500))
fig, (mag_ax, phase_ax) = plt.subplots(2, 1, figsize=(3.22, 2.33), sharex=True)
mag_ax.semilogx(omega, 20 * np.log10(mag), color='#0055A4')
phase_ax.semilogx(omega, np.degrees(phase), color='#0055A4')
mag_ax.set_ylabel('magnitude (dB)'); mag_ax.set_ylim(-22, 2); mag_ax.set_yticks([-20, -10, 0])
phase_ax.set_ylabel('phase (deg)'); phase_ax.set_ylim(-95, 5); phase_ax.set_yticks([-90, -45, 0])
phase_ax.set_xlabel(r'frequency $\omega$ (rad/s)'); phase_ax.set_xlim(0.1, 10)
fig.align_ylabels()

# Save the Bode plot to a PDF file
plt.savefig('ch06-freqresponse-firstorder-bode.pdf')
plt.close(fig)
