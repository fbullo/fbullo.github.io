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

# Logistic equation: solve_ivp expects f(t, y, *args)
def logistic_equation(t, x, r, kappa):
    return r * (1 - x / kappa) * x

# Parameters
r = 0.1   # growth rate
kappa = 100   # carrying capacity

# Initial conditions and time range of integration
initial_conditions = [1, 5, 10, 25, 50, 75, 125, 150, 175]
T = 120.0         # maximum time
dt = 0.1          # time step
times = np.linspace(0.0, T, int(T/dt) + 1)
colors = ['#471b00', '#662700', '#843200', '#a43e00', '#c24a00', '#e05500', '#ff6100']

# Numerically solve the ODE and plot solution
plt.figure(figsize=(5.51, 2.5))
for i, x0 in enumerate(initial_conditions):
    sol = solve_ivp( logistic_equation, t_span=(0, T),
        y0=[x0], args=(r, kappa), t_eval=times,
        rtol=1e-8, atol=1e-10, method="RK45")
    plt.plot(sol.t, sol.y[0], label=f'$x(0)= {x0}$', color=colors[i % len(colors)])

# Labels, legend, axes
plt.xlabel(r"time $t$ (days)"); plt.ylabel(r"population size $x(t)$")
plt.legend(loc='upper right', ncol=3); plt.xlim(0, 120); plt.ylim(0, 180); plt.yticks([0, 50, 100, 150])

# Save to PDF
plt.savefig("ch01-logistic-equation.pdf")
