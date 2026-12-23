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

# System parameters
natural_frequency = 1.0  # Natural frequency of the system (omega_n)

# Time parameters
t = np.linspace(0, 300, 2000)  # Time vector

# Beta values - ratio of input frequency to natural frequency
betas = [0.01, 0.1, 0.5, 0.95, 1.0, 1.025, 1.5, 3.0, 9.0]
names = {0.95: " (beats)", 1.0: " (resonance)", 1.025: " (beats)"}

# One figure of nine panels for each damping ratio
def generate_plots(damping_ratio, file_name):
    # Create a second-order system
    num = [natural_frequency**2]  # Numerator coefficients
    den = [1, 2 * damping_ratio * natural_frequency, natural_frequency**2]  # Denominator coefficients
    system = ctrl.TransferFunction(num, den)

    fig, axs = plt.subplots(3, 3, figsize=(6.38, 3.3), sharex=True, sharey=True)
    for ax, beta in zip(axs.flat, betas):
        input_frequency = beta * natural_frequency  # Input frequency (omega)
        # Sinusoidal input
        input_signal = np.sin(input_frequency * t)
        # Compute forced response
        t_out, response = ctrl.forced_response(system, T=t, U=input_signal)

        ax.plot(t_out, input_signal, color='#949494', linewidth=0.4, label='input $u(t)$')
        ax.plot(t_out, response, color='#0055A4', linewidth=0.4, label='output $y(t)$')
        ax.set_title(f'$\\omega/\\omega_{{\\textup{{n}}}}={beta:g}${names.get(beta, "")}')
        ax.set_xlim(0, 300)
        ax.set_ylim(-25, 25)  # Fixed y-axis range for all plots
        ax.set_yticks([-20, 0, 20])
    for ax in axs[2]:
        ax.set_xlabel('time $t$')
    legend = fig.legend(*axs[0, 0].get_legend_handles_labels(), loc='outside upper center', ncol=2,
                        borderaxespad=0, frameon=False)
    for handle in legend.get_lines():
        handle.set_linewidth(1.5)
    fig.savefig(file_name)
    plt.close(fig)

# Undamped system
generate_plots(0.0, "ch06-freqresponse-undamped.pdf")

# Lightly damped system
generate_plots(0.001, "ch06-freqresponse-lightlydamped.pdf")

# Lightly damped system, larger damping
generate_plots(0.01, "ch06-freqresponse-damped.pdf")
