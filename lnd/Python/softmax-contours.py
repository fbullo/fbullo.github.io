# Python script of the textbook "Lectures on Neural Dynamics",
# by Francesco Bullo, https://fbullo.github.io/lnd

import numpy as np
import matplotlib.pyplot as plt

# Enable LaTeX rendering with default serif font
plt.rcParams.update({
    "text.usetex": True,
    "font.family": "serif",
    "font.serif": ["Computer Modern Roman"]
})

# Create a meshgrid of x1 and x2
x1 = np.linspace(-3, 3, 300)
x2 = np.linspace(-3, 3, 300)
X1, X2 = np.meshgrid(x1, x2)

# Temperature values to explore
temperatures = [0.2, 0.5, 1, 2, 5]
temperatures = [0.1, 0.5, 1, 2, 10]

# Set up plot grid
fig, axes = plt.subplots(1, 5, figsize=(20, 4), constrained_layout=True)

# Compute and plot softmax(x1) for each temperature
for ax, tau in zip(axes, temperatures):
    exp_X1_tau = np.exp(X1 / tau)
    exp_X2_tau = np.exp(X2 / tau)
    sum_exp_tau = exp_X1_tau + exp_X2_tau
    softmax_X1_tau = exp_X1_tau / sum_exp_tau

    contour = ax.contourf(
        X1, X2, softmax_X1_tau,
        levels=np.linspace(0, 1, 100),
        cmap='coolwarm'
    )

    ax.set_title(rf"$\tau = {tau}$", fontsize=22)
    ax.set_xlabel(r"$x_1$", fontsize=22)
    ax.set_ylabel(r"$x_2$", fontsize=22)

    ax.set_xticks([-2, 0, 2])
    ax.set_yticks([-2, 0, 2])
    ax.tick_params(axis='both', labelsize=16)

# Add colorbar to the right with fixed range 0 to 1
cbar = fig.colorbar(contour, ax=axes.ravel().tolist())
# cbar.set_label(r"$\mathrm{softmax}_{\tau}(x_1,x_2)_1$", fontsize=22)
cbar.set_ticks([0, 0.25, 0.5, 0.75, 1.0])
cbar.ax.tick_params(labelsize=16)

# Save to PDF
plt.savefig("softmax-contours.pdf")

