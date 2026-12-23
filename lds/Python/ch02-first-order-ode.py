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

# Differential equation model of the dynamical system
def model(t, v, b, m, f):
    dvdt = - (b/m) * v + f(t)/m
    return dvdt

# Parameters and time array
b = 4; m = 3; t = np.linspace(0, 10, 500)
# Force with a step change at time 5
def f(t):
    if t < 5:
        return 20
    else:
        return 30

# Initial conditions
v0_values = [2, 3, 4, 5, 6, 7, 8];

# Numerically integrate and plot solutions for each initial condition.
plt.figure(figsize=(4.19, 2.81));  # Colors are (from darker to lighter)
oranges = ['#471b00', '#662700', '#843200', '#a43e00', '#c24a00', '#e05500', '#ff6100']
for idx, v0 in enumerate(v0_values):
    v = solve_ivp(model, (0, 10), [v0], t_eval=t, args=(b, m, f), rtol=1e-8).y[0]
    plt.plot(t, v, label=f'$v_0={v0}$', color=oranges[idx])

# Annotate and save the plot
plt.xlabel('time $t$'); plt.ylabel('state $v(t)$'); plt.legend(ncol=2, loc='lower right')
plt.xlim(0, 10); plt.savefig("ch02-first-order-ode.pdf")

# Second figure: Illustrate time constant
tau = m / b;  x0 = 1
def fzero(t):
    return 0

# Numerically integrate and plot solution for the given initial condition
plt.figure(figsize=(5.80, 2.14));
x = solve_ivp(model, (0, 10), [x0], t_eval=t, args=(b, m, fzero), rtol=1e-8).y[0]
plt.plot(t, x, color='#0055A4', zorder=2)

# Add tangent line at t=0. For x(t) = e^(-t/tau), the derivative at t=0 is dx/dt|_{t=0} = -1/tau
# So the tangent line is: x(0) + (dx/dt|_{t=0}) * t = 1 - t/tau
t_tangent = np.linspace(0, 2*tau, 100); tangent_line = x0 - t_tangent/tau
plt.plot(t_tangent, tangent_line, color='#d35000', linestyle='--', linewidth=1, zorder=1)

# Highlighting the time constants
time_constants = [tau, 2*tau, 3*tau, 4*tau, 5*tau]
for tc in time_constants:
    plt.axvline(x=tc, color='#666666', linestyle='--', linewidth=0.8)
plt.xticks(time_constants, [r'${} \tau$'.format(int(tc/tau)) for tc in time_constants])

# Drawing the 1% horizontal dashed line
one_percent_value = 0.01; exp_value = np.exp(-1);
plt.axhline(y=one_percent_value, color='#666666', linestyle='--', linewidth=0.8)
plt.annotate(r'$1\% > \mathrm{e}^{-5} \approx 0.67\%$', (6*tau, one_percent_value), textcoords="offset points", xytext=(0,4), ha='left')
plt.axhline(y=exp_value, color='#666666', linestyle='--', linewidth=0.8)
plt.annotate(r'$\mathrm{e}^{-1}\approx 36.8\%$', (6*tau, exp_value), textcoords="offset points", xytext=(0,4), ha='left')

# Annotate and save the plot
plt.xlabel('time $t$'); plt.ylabel('state $x(t)$'); plt.yticks([0, 0.25, 0.5, 0.75, 1])
plt.xlim(0, 6); plt.ylim(-0, 1)
plt.savefig("ch02-first-order-ode-timeconstant.pdf")
