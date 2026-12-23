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

# Define the Lotka-Volterra equations
alpha = 0.1; beta = 0.02; gamma = 0.01; delta = 0.1
def lotka_volterra(t, x, alpha, beta, gamma, delta):
    x1, x2 = x
    dx1dt = alpha * x1 - beta * x1 * x2
    dx2dt = -delta * x2 + gamma * x1 * x2
    return [dx1dt, dx2dt]

# Solve the equations:
initial_condition = (20, 5)
T = 200; dt = 0.1
times = np.linspace(0.0, T, int(T/dt) + 1)
sol = solve_ivp(lotka_volterra,
    t_span=(times[0], times[-1]),
    y0=initial_condition,
    args=(alpha, beta, gamma, delta),
    t_eval=times,
    rtol=1e-8, atol=1e-10, method="RK45")

# Plot the solution as a function of time
fig = plt.figure(figsize=(2.77, 1.6))
plt.plot(sol.t, sol.y[0], color='#0055A4', label='prey')
plt.plot(sol.t, sol.y[1], color='#d35000', ls='--', label='predator')
plt.xlabel(r"time $t$"); plt.ylabel("population size")
fig.legend(loc='outside upper center', ncol=2, borderaxespad=0, frameon=False)
plt.xlim(0, 200); plt.ylim(0, 22.25)
plt.savefig("ch01-lotka-volterra-predator-prey.pdf")

# Phase portrait
X1, X2 = np.meshgrid(np.linspace(0, 25, 20), np.linspace(0, 15, 20))
dX1, dX2 = lotka_volterra(0, [X1, X2], alpha, beta, gamma, delta)
magnitude = 2*np.sqrt(dX1**2 + dX2**2)

plt.figure(figsize=(2.77, 1.6)); plt.xlim(-0.3, 25); plt.ylim(-0.3, 15)
plt.streamplot(X1, X2, dX1, dX2, density=.95, color='#0085ff', linewidth=0.15*magnitude, arrowsize=0.6)

# Add the specific solution trajectory
plt.plot(sol.y[0], sol.y[1], color='#752d00', lw=1, label='Trajectory from (20,5)')
plt.scatter(10, 5, color='black', s=6, zorder=5);
plt.scatter(0, 0, color='black', s=6, zorder=5);
plt.xlabel('prey $x_1$'); plt.ylabel('predator $x_2$')
plt.savefig("ch01-lotka-volterra-predator-prey-phase.pdf")
