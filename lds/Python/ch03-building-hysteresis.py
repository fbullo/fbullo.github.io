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

def heat_flow_dynamics(T1, T2, T3, c1, c2, c3, r12, r23, k, Tac, Text):
    u = 1.0 if T3 > 24.0 else (0.0 if T3 < 22.0 else u_prev[0]) 
    u_prev[0] = u          ## hysteresis control
    T1_dot = (T2 - T1) / (r12 * c1) + (Text - T1) / (r1ext * c1)
    T2_dot = (T1 - T2) / (r12 * c2) + (T3 - T2) / (r23 * c2)
    T3_dot = (T2 - T3) / (r23 * c3) + k * u * (Tac - T3) / c3
    return T1_dot, T2_dot, T3_dot, u

# Parameters
c1, c2, c3, r12, r23, r1ext, Text, Tac, k = 1e6, 1e6, 1e6, 0.002, 0.009, 0.005, 30, 20, 300  # J/K, K/W, C, W/K
t_end = 54000; dt = t_end / 24000; times = np.arange(0, t_end + dt, dt)

# Initialize values
T1, T2, T3 = 15.0, 18.0, 27.0
u_prev = [1.0 if T3 > 24.0 else 0.0]
T1_vals, T2_vals, T3_vals, u_vals = [T1], [T2], [T3], [u_prev[0]]
for t in times[1:]:
    T1_dot, T2_dot, T3_dot, u = heat_flow_dynamics(T1, T2, T3, c1, c2, c3, r12, r23, k, Tac, Text);  T1 += dt * T1_dot; T2 += dt * T2_dot; T3 += dt * T3_dot
    T1_vals.append(T1); T2_vals.append(T2); T3_vals.append(T3); u_vals.append(u)

# Create the figure: temperatures above, control signal below
fig, (ax1, ax2) = plt.subplots(2, 1, figsize=(3.87, 2.57), sharex=True, height_ratios=[3, 1])
blues = ['#002447', '#003c76', '#0055A4', '#006CD4', '#0085ff', '#239cff', '#58b1ff']
orngs = ['#471b00', '#752d00', '#a43e00', '#d35000', '#ff6100', '#ff7f1a', '#ff9b56']

# First subplot (Temperatures)
ax1.plot(times, T1_vals, color=blues[1]); ax1.plot(times, T2_vals, color=blues[3]); ax1.plot(times, T3_vals, color=blues[4])
for y, name in [(22, 'lower bound'), (24, 'upper bound')]:
    ax1.axhline(y=y, color=orngs[3], linestyle='--', linewidth=1)
    ax1.text(53900, y + (0.3 if y == 24 else -0.3), rf'{name} ${y}^\circ$C', color='#cc4d00', ha='right',
             va='bottom' if y == 24 else 'top', fontsize=8, bbox=dict(facecolor='white', edgecolor='none', pad=1))
ax1.set_ylabel(r'temperature ($^\circ$C)'); ax1.set_ylim(15, 30); ax1.set_yticks([15, 20, 25, 30])
for x, y, label in [(9000, 25, '$T_1(t)$'), (18000, 26.25, '$T_2(t)$'), (27000, 23, '$T_3(t)$')]:
    ax1.text(x, y, label, ha='center', va='center', bbox=dict(facecolor='white', edgecolor='none', pad=1))

# Second subplot (Control signal)
ax2.plot(times, u_vals, color='black', lw=1); ax2.set_xlabel(r'time $t$ (h)'); ax2.set_ylabel('$u(t)$')
ax2.set_xlim(0, t_end); ax2.set_xticks([0, 18000, 36000, 54000], ['0', '5', '10', '15'])
ax2.set_yticks([0, 1], ['OFF', 'ON']); ax2.set_ylim(-0.1, 1.1); fig.align_ylabels()

# Save the figure
plt.savefig("ch03-building-hysteresis.pdf")
