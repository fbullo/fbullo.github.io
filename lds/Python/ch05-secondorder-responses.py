# Python script of the textbook "Lectures on Dynamical Systems",
# by Francesco Bullo, https://fbullo.github.io/lds
# Copyright (c) 2023-2026 Francesco Bullo.  MIT License:
# https://opensource.org/license/mit

# Python libraries
import numpy as np; import matplotlib.pyplot as plt; import control as ctrl
# Figure style of the book. Each figure is saved at its printed size: figsize is in inches
plt.rcParams.update({"text.usetex": True, "font.family": "serif", "font.serif": ["Computer Modern Roman"],
    "font.size": 9, "axes.titlesize": 9, "xtick.labelsize": 8, "ytick.labelsize": 8, "legend.fontsize": 8,
    "lines.linewidth": 1.5, "axes.linewidth": 0.6, "xtick.major.width": 0.6, "ytick.major.width": 0.6,
    "axes.grid": True, "grid.color": "#cccccc", "grid.linewidth": 0.5, "axes.axisbelow": True,
    "legend.framealpha": 1, "legend.edgecolor": "#cccccc", "legend.fancybox": False,
    "patch.linewidth": 0.5, "figure.constrained_layout.use": True})

# Define the parameters of the system
natural_frequency = 1.0  # Natural frequency, omega_n
damping_ratios = [0.0, 0.2, 0.4, 0.8, 1.0, 1.5, 3.0]  # Damping ratios, zeta

# Define time range for the simulation
t = np.linspace(0, 12, 1000); ramp_input = t  # Unit ramp input
colors = ['#471b00', '#662700', '#843200', '#a43e00', '#c24a00', '#e05500', '#ff6100']

# Initialize the figure for impulse, step, and ramp response, with one time axis
fig, axs = plt.subplots(3, 1, figsize=(4.51, 4.4), sharex=True)

# Loop through each damping ratio and plot impulse, step, and ramp responses
for idx, zeta in enumerate(damping_ratios):
    # Define the transfer function of the second-order system
    num = [natural_frequency**2]; den = [1, 2 * zeta * natural_frequency, natural_frequency**2]
    system = ctrl.TransferFunction(num, den)
    line_style = '--' if idx == 4 else '-'   # the critically damped case

    # Compute and plot the impulse response
    t_impulse, y_impulse = ctrl.impulse_response(system, T=t)
    axs[0].plot(t_impulse, y_impulse, line_style, color=colors[idx])

    # Compute and plot the step response
    t_step, y_step = ctrl.step_response(system, T=t)
    axs[1].plot(t_step, y_step, line_style, color=colors[idx])

    # Compute and plot the ramp response
    t_ramp, y_ramp = ctrl.forced_response(system, T=t, U=ramp_input)
    axs[2].plot(t_ramp, y_ramp, line_style, label=f'$\\zeta = {zeta:g}$', color=colors[idx])

# Set plot properties
axs[0].set_xlim(0, 12); axs[0].set_ylim(-1.1, 1.65); axs[0].set_ylabel(r'$y_{\mathrm{impulse}}(t)$')
axs[1].set_ylim(-0.1, 2.65); axs[1].set_ylabel(r'$y_{\mathrm{step}}(t)$')
axs[2].set_ylim(0, 12); axs[2].set_yticks([0, 3, 6, 9, 12]); axs[2].set_ylabel(r'$y_{\mathrm{ramp}}(t)$'); axs[2].set_xlabel('time $t$')
axs[2].legend(loc='upper left', ncol=3, columnspacing=1, handlelength=1.5)
fig.align_ylabels()

# Thin arrows across the curves where they are ordered by zeta, with the label next to the tail
for ax, x, tail, tip, side in [(axs[0], 1.2, 1.35, 0.08, 'left'), (axs[1], 2.2, 2.35, 0.25, 'left'),
                               (axs[2], 10, 11.3, 4.6, 'right')]:
    ax.annotate('', xy=(x, tip), xytext=(x, tail),
                arrowprops=dict(arrowstyle='-|>', color='#4d4d4d', lw=0.8, shrinkA=0, shrinkB=0))
    ax.annotate(r'increasing $\zeta$', xy=(x, tail), xytext=(4 if side == 'left' else -4, 0),
                textcoords='offset points', ha=side, va='center', color='#4d4d4d')

# Save the plot to a PDF file
plt.savefig('ch05-secondorder-responses.pdf')
