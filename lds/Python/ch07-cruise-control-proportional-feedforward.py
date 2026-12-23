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
tau = 5                      # system time constant (slow system)
d = 0                        # no disturbance: isolate reference feedforward
kp = [0.1, 1, 10, 100]       # control gain (multiple values)
kff = .9 / ksys              # feedforward control gain

# Define the ODE for the cruise control system
def cruise_ctrl_ode(t, y, K, tau, ref_speed, d):
    speed = y[0]
    feedback_ctrl = K * (ref_speed - speed)
    feedforward_ctrl = kff * ref_speed
    acceleration = (-speed + ksys * (feedforward_ctrl + feedback_ctrl + d)) / tau
    dydt = [acceleration]
    return dydt

# Initial conditions: 50 mph.  Time span for simulation
initial_speed = 50;          # initial speed (mph)
ref_speed = 60         # desired speed (mph)
init_cond = [initial_speed]; t_span = (0, 6)

# Create a figure with two subplots
fig, (ax1, ax2) = plt.subplots(2, 1, figsize=(3.87, 3.2), sharex=True)
colors = ['#752d00', '#a43e00', '#d35000', '#ff6100']
feedforward_input = kff * ref_speed

# Solve the ODE and plot the results for each value of K
for i, K in enumerate(kp):
    solution = solve_ivp(cruise_ctrl_ode, t_span, init_cond, args=(K, tau, ref_speed, d), t_eval=np.arange(0, 6, 0.01), method='LSODA')
    time = solution.t
    speed = solution.y[0]
    feedback_ctrl = [K * (ref_speed - speed[j]) for j in range(len(time))]
    total_ctrl = [u + feedforward_input for u in feedback_ctrl]
    ax1.plot(time, speed, label=f'$k_{{\\mathrm{{P}}}} = {K}$', color=colors[i], ls=['-', '--', '-.', ':'][i])
    # lower plot: feedback input solid, total input dashed, in the color of the gain
    ax2.plot(time, feedback_ctrl, color=colors[i], lw=1)
    ax2.plot(time, total_ctrl, color=colors[i], linestyle='--', lw=1)

ax1.set_ylabel(r'speed $v(t)$ (mph)'); ax1.set_ylim(35, 65); ax1.set_yticks([40, 50, 60])
ax1.legend(loc='lower right', ncol=2)
ax2.axhline(feedforward_input, color='black', linestyle=':', lw=1)
ax2.set_xlabel(r'time $t$ (s)'); ax2.set_ylabel(r'control input $u(t)$')
ax2.set_xlim(0, 6); ax2.set_ylim(0, 40); ax2.set_yticks([0, 10, 20, 30, 40])
key = [plt.Line2D([], [], color='black', lw=1, ls=ls) for ls in ['-', '--', ':']]
ax2.legend(key, [r'$u_{\mathrm{fb}}$', r'$u$', r'$u_{\mathrm{ff}}=k_{\mathrm{ff}}r$'], loc='upper right', ncol=3)
fig.align_ylabels()

plt.savefig('ch07-cruise-control-proportional-feedforward.pdf')
