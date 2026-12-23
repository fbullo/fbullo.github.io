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
# desired natural frequency and damping ratio:
omegan_desired = 1
zeta_desired = .6
# note: zeta_desired > 1/(2 tau omegan_desired)  = 1/(2 x 5) = 1/10.
ki = tau * omegan_desired**2 / ksys
kp = (2 * tau * omegan_desired * zeta_desired - 1) / ksys

# Define the ODE for the cruise control system
def cruise_control_ode(t, y, kp, ki, tau, reference_speed, d):
    speed, integral = y
    error = reference_speed - speed
    control_input = kp * error + ki * integral
    acceleration = (-speed + ksys * (control_input + d)) / tau
    dydt = [acceleration, error]
    return dydt

# Initial conditions and time span
reference_speed = 60               # Desired speed (mph)
initial_speeds = [40, 50, 55, 65]  # Various initial speeds
t_span = (0, 10) 

# Create a figure with two subplots
fig, (ax1, ax2) = plt.subplots(2, 1, figsize=(3.63, 2.95), sharex=True)
colors = ['#752d00', '#a43e00', '#d35000', '#ff6100']; styles = ['-', '--', '-.', ':']

# Solve the ODE and plot the results for each initial speed
for i, initial_speed in enumerate(initial_speeds):
    initial_conditions = [initial_speed, 0]  # v(0) and integral state z(0)
    solution = solve_ivp(cruise_control_ode, t_span, initial_conditions,
                         args=(kp, ki, tau, reference_speed, d), 
                         t_eval=np.arange(0, 10, 0.01), method='LSODA')
    time = solution.t; speed = solution.y[0]
    control_input = [kp * (reference_speed - speed[j]) + ki * solution.y[1][j] for j in range(len(time))]

    # Plot the speed in the first subplot and control signal in the second
    ax1.plot(time, speed, label=f'$v(0) = {initial_speed}$', color=colors[i], ls=styles[i])
    ax2.plot(time, control_input, color=colors[i], ls=styles[i])
ax1.set_ylabel(r'speed $v(t)$ (mph)'); ax1.set_ylim(30, 70); ax1.set_yticks([30, 40, 50, 60, 70])
ax2.set_xlabel(r'time $t$ (s)'); ax2.set_ylabel(r'control input $u(t)$'); ax2.set_xlim(0, 10); ax2.set_ylim(-20, 50)
ax2.set_yticks([-20, 0, 20, 40])
fig.legend(loc='outside upper center', ncol=4, borderaxespad=0, frameon=False, handlelength=2, columnspacing=1)
fig.align_ylabels()

# Save the plot to a PDF file
plt.savefig('ch07-cruise-control-proportional-integral-design.pdf')
