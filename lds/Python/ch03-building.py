# Python script of the textbook "Lectures on Dynamical Systems",
# by Francesco Bullo, https://fbullo.github.io/lds
# Copyright (c) 2023-2026 Francesco Bullo.  MIT License:
# https://opensource.org/license/mit

# Python libraries
import numpy as np; import matplotlib.pyplot as plt; from scipy.integrate import solve_ivp
# Figure style of the book. Each figure is saved at its printed size: figsize is in inches
plt.rcParams.update({"text.usetex": True, "font.family": "serif", "font.serif": ["Computer Modern Roman"],
    "font.size": 9, "axes.titlesize": 9, "xtick.labelsize": 8, "ytick.labelsize": 8, "legend.fontsize": 8,
    "lines.linewidth": 1.5, "axes.linewidth": 0.6, "xtick.major.width": 0.6, "ytick.major.width": 0.6,
    "axes.grid": True, "grid.color": "#cccccc", "grid.linewidth": 0.5, "axes.axisbelow": True,
    "legend.framealpha": 1, "legend.edgecolor": "#cccccc", "legend.fancybox": False,
    "patch.linewidth": 0.5, "figure.constrained_layout.use": True})

def heat_flow_dynamics(t, state, c1, c2, c3, r12, r23):
    T1, T2, T3 = state
    T1_dot = (T2 - T1) / (r12 * c1)
    T2_dot = (T1 - T2) / (r12 * c2) + (T3 - T2) / (r23 * c2)
    T3_dot = (T2 - T3) / (r23 * c3)
    return [T1_dot, T2_dot, T3_dot]

# Parameters for the heat flow system
c1 = 1e6  # Heat capacity of room 1 (J/K)
c2 = 1e6  # Heat capacity of room 2 (J/K)
c3 = 1e6  # Heat capacity of room 3 (J/K)
r12 = 0.002  # Thermal resistance between rooms 1 and 2 (K/W)
r23 = 0.009  # Thermal resistance between rooms 2 and 3 (K/W)

# Time array and initial conditions: [T1, T2, T3]
t = np.linspace(0, 18000, 12000)
initial_conditions = [20.0, 28.0, 35.0]
sol = solve_ivp(heat_flow_dynamics, [t[0], t[-1]], initial_conditions, t_eval=t, args=(c1, c2, c3, r12, r23), method='RK45')

# Plotting
plt.figure(figsize=(3.87, 2.13))
blues = ['#002447', '#003c76', '#0055A4', '#006CD4', '#0085ff', '#239cff', '#58b1ff']; oranges = ['#471b00', '#752d00', '#a43e00', '#d35000', '#ff6100', '#ff7f1a', 'ff9b56']
plt.plot(sol.t, sol.y[0], color=blues[1]); plt.plot(sol.t, sol.y[1], color=blues[3]); plt.plot(sol.t, sol.y[2], color=blues[4])

# Add LaTeX labels to the plot
for x, y, label in [(3000, 24.5, '$T_1(t)$'), (6000, 26.6, '$T_2(t)$'), (9000, 29.5, '$T_3(t)$')]:
    plt.text(x, y, label, ha='center', va='center', bbox=dict(facecolor='white', edgecolor='none', pad=1))

plt.xlabel(r'time $t$ (h)'); plt.ylabel(r'temperature ($^\circ$C)'); plt.yticks([20, 25, 30, 35])
plt.xticks([3600*h for h in range(6)], ['0', '1', '2', '3', '4', '5']); plt.xlim(0, 18000)
plt.savefig("ch03-building.pdf")
