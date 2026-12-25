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

def heat_flow_dynamics(t, state, c1, c2, c3, r12, r23, k, Tac, Text):
    T1, T2, T3 = state
    u = 1.0 if T3 > 23.0 else 0.0    ## on off control
    air_conditioning = k * u * (Tac - T3)
    T1_dot = (T2 - T1) / (r12 * c1) + (Text - T1) / (r1ext * c1)
    T2_dot = (T1 - T2) / (r12 * c2) + (T3 - T2) / (r23 * c2)
    T3_dot = (T2 - T3) / (r23 * c3) + air_conditioning / c3
    return [T1_dot, T2_dot, T3_dot, u]

# Parameters for the heat flow system
c1, c2, c3, r12, r23, r1ext, k = 1e6, 1e6, 1e6, 0.002, 0.009, 0.005, 300  # J/K, K/W, W/K
Text, Tac = 30, 20; initial_conditions = [17.0, 18.0, 27.0]
t = np.linspace(0, 18000, 18000)  

def wrap_dynamics(t, y): 
    return heat_flow_dynamics(t, y, c1, c2, c3, r12, r23, k, Tac, Text)[:3]

sol = solve_ivp(wrap_dynamics, [t[0], t[-1]], initial_conditions, t_eval=t, method='LSODA'); u_values = [heat_flow_dynamics(ti, y, c1, c2, c3, r12, r23, k, Tac, Text)[3] for ti, y in zip(sol.t, sol.y.T)]

# Create the figure: temperatures above, control signal below
fig, (ax1, ax2) = plt.subplots(2, 1, figsize=(3.87, 2.57), sharex=True, height_ratios=[3, 1])
blues = ['#002447', '#003c76', '#0055A4', '#006CD4', '#0085ff', '#239cff', '#58b1ff']
oranges = ['#471b00', '#752d00', '#a43e00', '#d35000', '#ff6100', '#ff7f1a', 'ff9b56']

# First subplot (Temperatures)
ax1.plot(sol.t, sol.y[0], color=blues[1]); ax1.plot(sol.t, sol.y[1], color=blues[3]); ax1.plot(sol.t, sol.y[2], color=blues[4])
ax1.axhline(y=23, color=oranges[3], linestyle='--', linewidth=1)
ax1.text(17900, 23.3, r'target $23^\circ$C', color='#cc4d00', ha='right', va='bottom', fontsize=8, bbox=dict(facecolor='white', edgecolor='none', pad=1))
ax1.set_ylabel(r'temperature ($^\circ$C)'); ax1.set_ylim(16, 28); ax1.set_yticks([16, 20, 24, 28])

# Add LaTeX labels to the plot
for x, y, label in [(10000, 25.7, '$T_1(t)$'), (15000, 25.9, '$T_2(t)$'), (8000, 22.5, '$T_3(t)$')]:
    ax1.text(x, y, label, ha='center', va='center', bbox=dict(facecolor='white', edgecolor='none', pad=1))

# Second subplot (Control signal)
ax2.plot(sol.t, u_values, color='black', lw=0.5); ax2.set_xlabel(r'time $t$ (h)'); ax2.set_ylabel('$u(t)$')
ax2.set_xlim(0, 18000); ax2.set_xticks([3600*h for h in range(6)], ['0', '1', '2', '3', '4', '5'])
ax2.set_yticks([0, 1], ['OFF', 'ON']); ax2.set_ylim(-0.1, 1.1); fig.align_ylabels()
plt.savefig("ch03-building-onoff.pdf")
