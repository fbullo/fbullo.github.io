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
# Parametrized closed-loop pole plot for the Chapter 8 exercise "A parametrized pole plot
# for unmodeled dynamics"
from pathlib import Path

blues = [
    "#002447", "#003c76", "#0055A4", "#006CD4",
    "#0085ff", "#239cff", "#58b1ff",
]
oranges = [
    "#471b00", "#752d00", "#a43e00", "#d35000",
    "#ff6100", "#ee7103", "#db7d36",
]
grays = [
    "#1a1a1a", "#333333", "#4d4d4d", "#666666",
    "#999999", "#cccccc", "#e6e6e6", "#f5f5f5",
]

zeta = 0.4
tau = 1.0
fast_time_constant = 0.1
omega_threshold = 8.8
omega_stable = 6.0
omega_unstable = 11.0


def poles(omega_n):
    """Roots of tau*T*s^3 + (T+tau)*s^2 + 2*zeta*tau*omega_n*s
    + tau*omega_n^2.
    """
    coefficients = [
        tau * fast_time_constant,
        fast_time_constant + tau,
        2.0 * zeta * tau * omega_n,
        tau * omega_n**2,
    ]
    return np.roots(coefficients)


def ordered_poles(omega_n):
    """Return the lower, real, and upper roots in a consistent order."""
    roots = poles(omega_n)
    real_index = np.argmin(np.abs(roots.imag))
    real_root = roots[real_index]
    pair = np.delete(roots, real_index)
    lower_root = pair[np.argmin(pair.imag)]
    upper_root = pair[np.argmax(pair.imag)]
    return np.array([lower_root, real_root, upper_root])


omega_values = np.linspace(1.5, 12.5, 600)
pole_branches = np.array([ordered_poles(value) for value in omega_values])

stable_poles = ordered_poles(omega_stable)
threshold_poles = ordered_poles(omega_threshold)
unstable_poles = ordered_poles(omega_unstable)

fig, ax = plt.subplots(figsize=(3.74, 2.78))
ax.axvspan(0.0, 2.0, color="#f9eadf", zorder=0)   # oranges[6] at 16 percent on white
ax.axvline(0.0, color="black", lw=0.6)
ax.axhline(0.0, color="black", lw=0.6)

ax.plot(
    pole_branches[:, 0].real, pole_branches[:, 0].imag,
    color=blues[2], label="complex-conjugate pole paths",
)
ax.plot(
    pole_branches[:, 2].real, pole_branches[:, 2].imag,
    color=blues[2],
)
ax.plot(
    pole_branches[:, 1].real, pole_branches[:, 1].imag,
    color=grays[2], label="real-pole path",
)


def add_direction_arrow(branch_index, omega_location, color):
    index = np.searchsorted(omega_values, omega_location)
    start = pole_branches[index, branch_index]
    end = pole_branches[index + 12, branch_index]
    ax.annotate(
        "", xy=(end.real, end.imag), xytext=(start.real, start.imag),
        arrowprops={"arrowstyle": "-|>", "color": color, "lw": 1.2, "mutation_scale": 8},
    )


add_direction_arrow(0, 7.0, blues[2])
add_direction_arrow(1, 7.0, grays[2])
add_direction_arrow(2, 7.0, blues[2])

ax.scatter(
    stable_poles.real, stable_poles.imag, s=20, marker="o",
    facecolor=blues[4], edgecolor=blues[0], linewidth=0.8, zorder=4,
    label=r"stable: $\omega_n=6$",
)
ax.scatter(
    threshold_poles.real, threshold_poles.imag, s=18, marker="D",
    facecolor="black", edgecolor="black", linewidth=0.8, zorder=5,
    label=r"threshold: $\omega_n=8.8$",
)
ax.scatter(
    unstable_poles.real, unstable_poles.imag, s=28, marker="X",
    facecolor=oranges[4], edgecolor=oranges[0], linewidth=0.8, zorder=5,
    label=r"unstable: $\omega_n=11$",
)

ax.text(
    1.2, 12.4, "unstable half-plane", color=oranges[2],
    ha="center", va="top", rotation=90,
)
ax.set_xlim(-14.0, 2.0)
ax.set_ylim(-13.0, 13.0)
ax.set_xticks(range(-14, 3, 4)); ax.set_yticks(range(-10, 11, 5))
ax.set_xlabel(r"$\mathrm{Re}(s)$")
ax.set_ylabel(r"$\mathrm{Im}(s)$")
ax.legend(loc="upper left")

output_path = Path(__file__).with_suffix(".pdf")
fig.savefig(output_path)
print(f"Saved {output_path}")
print(f"stable poles (omega_n={omega_stable:g}): {poles(omega_stable)}")
print(f"threshold poles (omega_n={omega_threshold:g}): {poles(omega_threshold)}")
print(f"unstable poles (omega_n={omega_unstable:g}): {poles(omega_unstable)}")
