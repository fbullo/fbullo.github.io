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
# Three cases: feedforward gain, grade d of the hill from t = 10, label and its height at the right end
cases = [(1 / ksys,   0,   r'$k_{\mathrm{ff}} = 1/k_{\mathrm{sys}}$, flat road', 61, 'bottom'),
         (0.9 / ksys, 0,   r'$k_{\mathrm{ff}} = 0.9/k_{\mathrm{sys}}$, flat road', 53, 'top'),
         (1 / ksys,   -10, r'$k_{\mathrm{ff}} = 1/k_{\mathrm{sys}}$, hill $d=-10$ from $t=10$', 29.5, 'top')]

# Define the ODE for the cruise control system with feedforward only
def cruise_ctrl_ode(t, y, kff, d_hill, ref_speed):
    speed = y[0]
    d = d_hill if t >= 10 else 0           # the hill starts at t = 10
    control_input = kff * ref_speed        # no measurement of the speed
    acceleration = (-speed + ksys * (control_input + d)) / tau
    return [acceleration]

# Initial conditions: 50 mph.  Time span for simulation
initial_speed = 50           # initial speed (mph)
ref_speed = 60               # desired speed (mph)
init_cond = [initial_speed]; t_span = (0, 30)

fig, ax = plt.subplots(figsize=(3.87, 2.0))
colors = ['#0055A4', '#d35000', '#752d00']; text_colors = ['#0055A4', '#cc4d00', '#752d00']
for i, (kff, d_hill, label, y, va) in enumerate(cases):
    solution = solve_ivp(cruise_ctrl_ode, t_span, init_cond, args=(kff, d_hill, ref_speed), t_eval=np.arange(0, 30, 0.01), max_step=0.05)
    ax.plot(solution.t, solution.y[0], color=colors[i], ls=['-', '--', '-.'][i])
    ax.text(29.5, y, label, color=text_colors[i], ha='right', va=va, fontsize=8,
            bbox=dict(facecolor='white', edgecolor='none', pad=1))
ax.axhline(ref_speed, color='black', linestyle=':', lw=1)
ax.text(0.5, ref_speed + 0.8, r'reference $r = 60$', va='bottom', fontsize=8)
ax.set_xlabel(r'time $t$ (s)'); ax.set_ylabel(r'speed $v(t)$ (mph)')
ax.set_xlim(0, 30); ax.set_ylim(25, 65); ax.set_xticks([0, 10, 20, 30]); ax.set_yticks([30, 40, 50, 60])

# Save the plot to a PDF file
plt.savefig('ch07-cruise-control-feedforward.pdf')
