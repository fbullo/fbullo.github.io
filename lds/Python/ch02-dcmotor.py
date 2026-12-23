# Python script of the textbook "Lectures on Dynamical Systems",
# by Francesco Bullo, https://fbullo.github.io/lds
# Copyright (c) 2023-2026 Francesco Bullo.  MIT License:
# https://opensource.org/license/mit

import numpy as np; from scipy.integrate import solve_ivp
import matplotlib.pyplot as plt
# Figure style of the book. Each figure is saved at its printed size: figsize is in inches
plt.rcParams.update({"text.usetex": True, "font.family": "serif", "font.serif": ["Computer Modern Roman"],
    "font.size": 9, "axes.titlesize": 9, "xtick.labelsize": 8, "ytick.labelsize": 8, "legend.fontsize": 8,
    "lines.linewidth": 1.5, "axes.linewidth": 0.6, "xtick.major.width": 0.6, "ytick.major.width": 0.6,
    "axes.grid": True, "grid.color": "#cccccc", "grid.linewidth": 0.5, "axes.axisbelow": True,
    "legend.framealpha": 1, "legend.edgecolor": "#cccccc", "legend.fancybox": False,
    "patch.linewidth": 0.5, "figure.constrained_layout.use": True})

def motor_dynamics(t, state, I_m, b, K_torque, L, R, K_velocity, V_input):
    theta_m, theta_m_dot, ic = state
    theta_m_ddot = (K_torque * ic - b * theta_m_dot) / I_m
    ic_dot = (V_input(t) - K_velocity * theta_m_dot - R * ic) / L
    return [theta_m_dot, theta_m_ddot, ic_dot]

# Parameters for the DC motor
I_m = 0.01         # Moment of inertia of the motor
b = 0.1            # Damping coefficient
K_torque = 0.01    # Torque constant
L = 0.5            # Motor inductance
R = 1              # Motor resistance
K_velocity = 0.01  # Back EMF constant

# Time array
t = np.linspace(0, 6, 1000)

# Voltage input: step function at 1V
V_input = lambda t: 1.0 if t > 1 else 0.0

# Initial conditions: [theta_m, theta_m_dot, ic]
initial_conditions = [0.0, 0.0, 0.0]
sol = solve_ivp(motor_dynamics, [t[0], t[-1]], initial_conditions, t_eval=t, args=(I_m, b, K_torque, L, R, K_velocity, V_input))

# Plotting: position, speed and current, one above the other, with one time axis
fig, axs = plt.subplots(3, 1, figsize=(3.87, 2.86), sharex=True)
labels = ['position (rad)', 'speed (rad/s)', 'current (A)']; colors = ['#0055A4', '#a43e00', '#ff6100']
for ax, y, label, color in zip(axs, sol.y, labels, colors):
    ax.plot(sol.t, y, color=color); ax.set_ylabel(label)
axs[2].set_xlim(0, 6); axs[2].set_xlabel('time $t$ (s)'); fig.align_ylabels()
plt.savefig("ch02-dcmotor.pdf")
