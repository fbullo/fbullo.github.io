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

# Constants
ksys = 3                     # system gain, we let kdist=ksys
tau = 5                      # Plant time constant (slow system)
d = -10                      # Disturbance
kp = [0.1, 1, 10, 100]       # Proportional control gain (multiple values)
ki = 1                       # Integral control gain

# Define the ODE for the cruise control system
def cruise_control_ode(t, y, KP, ki, tau, reference_speed, d):
    speed, integral = y
    error = reference_speed - speed
    control_input = KP * error + ki * integral
    acceleration = (-speed + ksys*(control_input + d)) / tau
    dydt = [acceleration, error]
    return dydt

# Initial conditions and time span
reference_speed = 60         # Desired speed (mph)
initial_conditions = [50, 0] # initial speed v(0) and initial integral state z(0)
t_span = (0, 12) 

# Create a figure with two subplots
fig, (ax1, ax2) = plt.subplots(2, 1, figsize=(3.87, 3.2), sharex=True)
colors = ['#752d00', '#a43e00', '#d35000', '#ff6100']

# Solve the ODE and plot the results for each value of K
for i, Kp in enumerate(kp):
    solution = solve_ivp(cruise_control_ode, t_span, initial_conditions,
args=(Kp, ki, tau, reference_speed, d), t_eval=np.arange(0, 12, 0.01),
                         method='LSODA')
    time = solution.t;  speed = solution.y[0]
    control_input = [Kp * (reference_speed - speed[j]) + ki * solution.y[1][j] for j in range(len(time))]

    # Plot the speed in the first subplot
    ax1.plot(time, speed, label=f'$k_{{\\mathrm{{P}}}} = {Kp}$', color=colors[i], ls=['-', '--', '-.', ':'][i])

    # Plot the control input in the second subplot
    ax2.plot(time, control_input, color=colors[i], ls=['-', '--', '-.', ':'][i])

ax1.set_ylabel(r'speed $v(t)$ (mph)'); ax1.set_ylim(40, 70); ax1.set_yticks([40, 50, 60, 70])
ax2.set_xlabel(r'time $t$ (s)'); ax2.set_ylabel(r'control input $u(t)$'); ax2.set_xlim(0, 12); ax2.set_ylim(0, 60)
ax2.set_xticks([0, 3, 6, 9, 12]); ax2.set_yticks([0, 20, 40, 60])
fig.legend(loc='outside upper center', ncol=4, borderaxespad=0, frameon=False, handlelength=2, columnspacing=1)
fig.align_ylabels()
closed_loop_poles = np.roots([tau, 1 + ksys * max(kp), ksys * ki])
slow_pole = np.max(np.real(closed_loop_poles))
slow_time_constant = -1 / slow_pole
ax1.text(.98, .05,
         fr'$k_{{\mathrm{{P}}}}={max(kp)}$: '
         fr'$\tau_{{\mathrm{{slow}}}}\approx{slow_time_constant:.0f}\,\mathrm{{s}}$',
         transform=ax1.transAxes, ha='right', va='bottom', fontsize=8, bbox=dict(facecolor='white', edgecolor='none', pad=1))

# Save the plot to a PDF file
plt.savefig('ch07-cruise-control-proportional-integral.pdf')
