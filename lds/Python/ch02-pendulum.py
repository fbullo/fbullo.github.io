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

# Pendulum dynamics
def pendulum(t, Y, g, ell):
    theta, omega = Y; dtheta = omega; domega = -g/ell * np.sin(theta)
    return [dtheta, domega]

# Parameters and time array
g   = 9.81    # gravity
ell = 1.0     # length of the pendulum
m   = 0.5     # mass (not directly used in the equations, but provided for completeness)
t = np.linspace(0, 10, 1000)

# Initial conditions: [theta0, omega0] and plot the solution
initial_conditions = [[.1*np.pi, 0], [.4*np.pi, 0], [.7*np.pi, 0], [.99*np.pi, 0]]
colors = ['#752d00', '#a43e00', '#d35000', '#ff6100']
plt.figure(figsize=(3.16, 1.75))

for idx, ic in enumerate(initial_conditions):
    Y = solve_ivp(pendulum, (0, 10), ic, t_eval=t, args=(g, ell), rtol=1e-8).y
    plt.plot(t, Y[0], label=f'theta0={ic[0]:.2f}, omega0={ic[1]:.2f}', color=colors[idx])

# Set y-ticks to be fractions of pi
plt.yticks( [-np.pi, -np.pi/2, 0, np.pi/2, np.pi],
            [r'$-\pi$', r'$-\pi/2$', '0', r'$\pi/2$', r'$\pi$'] )
plt.xlabel('time $t$'); plt.ylabel('$\\theta(t)$'); plt.xlim(0, 10);
plt.savefig("ch02-pendulum.pdf")

# Phase portrait
theta_range, omega_range = np.meshgrid(np.linspace(-2*np.pi, 2*np.pi, 20), np.linspace(-7, 7, 20))
dtheta, domega = pendulum(0, [theta_range, omega_range], g, ell)
magnitude = np.sqrt(dtheta**2 + domega**2)/2; plt.figure(figsize=(3.16, 1.75));
plt.streamplot(theta_range, omega_range, dtheta, domega, density=.5, linewidth=0.3*magnitude, color='#0085ff',
               broken_streamlines=False, arrowsize=0.6)

# Plotting the trajectories in the phase portrait
for idx, ic in enumerate(initial_conditions):
    Y = solve_ivp(pendulum, (0, 10), ic, t_eval=t, args=(g, ell), rtol=1e-8).y
    plt.plot(Y[0], Y[1], color=colors[idx], linewidth=1, label=f'theta0={ic[0]:.2f}, omega0={ic[1]:.2f}')

# Plotting the scatter points at theta = -2pi, -pi, 0, pi, 2pi
for scatter_theta in [-2*np.pi, -np.pi, 0, np.pi, 2*np.pi]:
    plt.scatter(scatter_theta, 0, color='black', s=6, zorder=5)
# Ticks at the multiples of pi/2, with labels at the multiples of pi
plt.xticks(np.pi/2 * np.arange(-4, 5), [r'$-2\pi$', '', r'$-\pi$', '', '0', '', r'$\pi$', '', r'$2\pi$'])
plt.xlabel('$\\theta$'); plt.ylabel(r'$\omega$'); plt.xlim([-2*np.pi, 2*np.pi]); plt.ylim([-7, 7])
plt.savefig("ch02-pendulum-phase.pdf")
