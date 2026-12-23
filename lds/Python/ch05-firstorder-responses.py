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

# Define a range of time constants and time range for the simulation
time_constants = [10, 8, 5, 3, 2, 1, 0.5]
t = np.linspace(0, 25, 1000)

# Define your preferred color vector
colors = ['#471b00', '#662700', '#843200', '#a43e00', '#c24a00', '#e05500', '#ff6100']

# Initialize the figure for impulse, step, and ramp responses: the step and ramp panels share the time axis
fig, axs = plt.subplots(3, 1, figsize=(4.51, 4.4))
axs[1].sharex(axs[2])

# Loop through each time constant and plot the impulse, step, and ramp responses
for idx, tau in enumerate(time_constants):
    # Define the transfer function of the first-order system
    system = ctrl.TransferFunction([1], [tau, 1])

    # Compute and plot the impulse response
    t_impulse, y_impulse = ctrl.impulse_response(system, T=t)
    axs[0].plot(t_impulse, y_impulse, color=colors[idx])

    # Compute and plot the step response
    t_step, y_step = ctrl.step_response(system, T=t)
    axs[1].plot(t_step, y_step, color=colors[idx])

    # Compute and plot the ramp response
    t_ramp, y_ramp = ctrl.forced_response(system, T=t, U=t)
    axs[2].plot(t_ramp, y_ramp, label=f'$\\tau = {tau}$', color=colors[idx])

# Plot unit step and unit ramp in gray
axs[1].plot(t, np.ones_like(t), color='#666666', linestyle='--', lw=0.8)
axs[2].plot(t, t, label='unit ramp', color='#666666', linestyle='--', lw=0.8)

# Axes: the impulse panel shows the first 5 time units only
axs[0].set_xlim(0, 5); axs[0].set_ylim(0, 2.1); axs[0].set_ylabel(r'$y_{\mathrm{impulse}}(t)$')
axs[1].set_xlim(0, 25); axs[1].set_ylim(0, 1.1); axs[1].set_ylabel(r'$y_{\mathrm{step}}(t)$')
axs[1].tick_params(labelbottom=False)
axs[2].set_ylim(0, 25); axs[2].set_ylabel(r'$y_{\mathrm{ramp}}(t)$'); axs[2].set_xlabel('time $t$')
axs[2].legend(loc='upper left', ncol=2, columnspacing=1, handlelength=1.5)
fig.align_ylabels()

# Add arrow with text
arrow = dict(boxstyle="rarrow,pad=0.4", fc="white", ec='#0055A4', lw=0.6)
axs[0].text(3.3, 0.8, "increasing $\\tau$", ha="center", va="center", rotation=-20, color='#0055A4', bbox=arrow)
axs[1].text(16, 0.35, "increasing $\\tau$", ha="center", va="center", rotation=-20, color='#0055A4', bbox=arrow)
axs[2].text(19.5, 4.5, "increasing $\\tau$", ha="center", va="center", rotation=-20, color='#0055A4', bbox=arrow)

plt.savefig('ch05-firstorder-responses.pdf')
