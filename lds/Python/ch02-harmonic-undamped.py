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
m = 1.0   # Mass
k = 2.0   # Stiffness

# Differential equations for undamped harmonic oscillator
def undamped_oscillator(t, state, k, m):
    x, v = state
    dxdt = v
    dvdt = - (k/m) * x
    return [dxdt, dvdt]

# Time vector
t = np.linspace(0, 14, 1000)

# Five different initial conditions [x0, v0]
initial_conditions = [ [2, 0],  [1, 0],  [.5, 0],  [.1, 0], [-1, 0]]
colors = ['#471b00','#752d00', '#a43e00', '#d35000', '#ff6100', '#ff7f1a']

# Plotting solutions as a function of time
fig = plt.figure(figsize=(3.16, 1.68)); plt.xlim(0, 14);
for idx, init_cond in enumerate(initial_conditions):
    sol = solve_ivp(undamped_oscillator, (t[0], t[-1]), init_cond, t_eval=t, args=(k, m), rtol=1e-8, atol=1e-10)
    plt.plot(t, sol.y[0], label=f'$x_0={init_cond[0]}$', color=colors[idx])

# The curves fill the plot: the names of the curves go above it
plt.ylabel('displacement $x(t)$'); plt.xlabel('time $t$')
fig.legend(loc='outside upper center', ncol=3, labelspacing=0.2, borderaxespad=0, frameon=False)
plt.savefig('ch02-harmonic-undamped.pdf')

# Phase portrait
X, Y = np.meshgrid(np.linspace(-2, 2, 20), np.linspace(-3, 3, 20))
U = Y; V = - (k/m) * X; magnitude = np.sqrt(U**2 + V**2)

plt.figure(figsize=(3.16, 1.68))
plt.xlim(-2, 2); plt.ylim(-3, 3); plt.scatter(0, 0, color='black', s=6, zorder=5)
plt.streamplot(X, Y, U, V, density=0.75, color='#0085ff', arrowsize=0.5, linewidth=0.3*magnitude)
plt.xlabel('displacement $x$'); plt.ylabel('velocity $v$')
plt.savefig('ch02-harmonic-undamped-phase.pdf')
