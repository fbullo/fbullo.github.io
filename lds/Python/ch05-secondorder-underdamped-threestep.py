# Python script of the textbook "Lectures on Dynamical Systems",
# by Francesco Bullo, https://fbullo.github.io/lds
# Copyright (c) 2023-2026 Francesco Bullo.  MIT License:
# https://opensource.org/license/mit

# Python libraries
import matplotlib.pyplot as plt; import numpy as np; import control as ctrl
# Figure style of the book. Each figure is saved at its printed size: figsize is in inches
plt.rcParams.update({"text.usetex": True, "font.family": "serif", "font.serif": ["Computer Modern Roman"],
    "font.size": 9, "axes.titlesize": 9, "xtick.labelsize": 8, "ytick.labelsize": 8, "legend.fontsize": 8,
    "lines.linewidth": 1.5, "axes.linewidth": 0.6, "xtick.major.width": 0.6, "ytick.major.width": 0.6,
    "axes.grid": True, "grid.color": "#cccccc", "grid.linewidth": 0.5, "axes.axisbelow": True,
    "legend.framealpha": 1, "legend.edgecolor": "#cccccc", "legend.fancybox": False,
    "patch.linewidth": 0.5, "figure.constrained_layout.use": True})
blues = ['#002447', '#0055A4', '#006CD4', '#0085ff']

# Define the system's denominator (common for all four step responses)
zeta_step = 0.4  # Damping ratio
natural_frequency = 1.0  # Natural frequency
denominator = [1, 2 * zeta_step * natural_frequency, natural_frequency**2]  # Denominator for second-order system

# Define the numerators for the four systems
numerators = [
    [1],        # Numerator for first system
    [1, 0],     # Numerator for second system
    [1, 1],     # Numerator for third system
    [-1, 1]     # Numerator for fourth system
]

# Create labels for each step response, with the common denominator D(s) in the legend title
labels = [
    'no zero: $G_1(s) = 1/D(s)$',
    'zero at origin: $G_2(s) = s/D(s)$',
    'left half-plane zero: $G_3(s) = (s+1)/D(s)$',
    'right half-plane zero: $G_4(s) = (-s+1)/D(s)$'
]

# Initialize the plot
fig = plt.figure(figsize=(5.16, 3.09))

# Define a custom time vector with higher resolution
time = np.linspace(0, 12, 1000)  # 0 to 12 seconds with 1000 points

# Loop through each numerator to calculate and plot the step response
for i, (numerator, label, color) in enumerate(zip(numerators, labels, blues[:4])):
    # Create transfer function
    sys_tf = ctrl.TransferFunction(numerator, denominator)

    # Compute step response
    time, step_response = ctrl.step_response(sys_tf, T=time)

    # Plot the step response; one line style per system, so that the
    # curves differ by more than their shade of blue
    line_style = ['--', '-', '-.', ':'][i]
    plt.plot(time, step_response, label=label, color=color, linestyle=line_style)

# Formatting the plot
plt.xlabel('time $t$')
plt.ylabel('$y_i(t)$')
plt.xlim(0, 10)
plt.ylim(-0.5, 1.5)   # the legend is above the plot
fig.legend(loc='outside upper center', ncol=2, borderaxespad=0, frameon=False, handlelength=2.5,
           columnspacing=1.5, title='$D(s) = s^2 + 0.8s + 1$', title_fontsize=8)

# Save the plot to a PDF file
plt.savefig('ch05-secondorder-underdamped-threestep.pdf')
plt.close()
