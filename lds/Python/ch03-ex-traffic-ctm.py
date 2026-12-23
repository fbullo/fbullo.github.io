# Python script of the textbook "Lectures on Dynamical Systems",
# by Francesco Bullo, https://fbullo.github.io/lds
# Copyright (c) 2023-2026 Francesco Bullo.  MIT License:
# https://opensource.org/license/mit

# Cell transmission model of a road with a traffic light at its end: density of the cars versus position and time
import numpy as np; import matplotlib.pyplot as plt
# Figure style of the book. Each figure is saved at its printed size: figsize is in inches
plt.rcParams.update({"text.usetex": True, "font.family": "serif", "font.serif": ["Computer Modern Roman"],
    "font.size": 9, "axes.titlesize": 9, "xtick.labelsize": 8, "ytick.labelsize": 8, "legend.fontsize": 8,
    "lines.linewidth": 1.5, "axes.linewidth": 0.6, "xtick.major.width": 0.6, "ytick.major.width": 0.6,
    "axes.grid": True, "grid.color": "#cccccc", "grid.linewidth": 0.5, "axes.axisbelow": True,
    "legend.framealpha": 1, "legend.edgecolor": "#cccccc", "legend.fancybox": False,
    "patch.linewidth": 0.5, "figure.constrained_layout.use": True})
from scipy.integrate import solve_ivp
from matplotlib.colors import LinearSegmentedColormap

n, ell = 20, 0.5                          # number of cells, length of a cell (km): a road of 10 km
v, w, rho_jam = 100.0, 20.0, 150.0        # free speed and wave speed (km/h), jam density (cars/km)
q_max = v * w * rho_jam / (v + w)         # capacity of the road: 2500 cars/h
q_in = 1500.0                             # flow of the cars that arrive at the road (cars/h)
t_red = 20 / 60                           # the light is red for the first 20 minutes (h)

def flows(t, rho):
    """The flows f_0, ..., f_n (cars/h). The flow f_i goes from cell i to cell i+1."""
    send = np.minimum(v * rho, q_max)                  # what each cell can send
    receive = np.minimum(q_max, w * (rho_jam - rho))   # what each cell can receive
    f = np.zeros(n + 1)
    f[0] = min(q_in, receive[0])                       # into the first cell
    f[1:n] = np.minimum(send[:-1], receive[1:])        # between neighbouring cells
    f[n] = 0.0 if t < t_red else send[-1]              # through the light
    return f

def cells(t, rho):
    f = flows(t, rho)
    return (f[:-1] - f[1:]) / ell                      # conservation of cars in each cell

rho0 = np.full(n, q_in / v)                            # free flow at 15 cars/km on the whole road
t = np.linspace(0, 1, 601)                             # one hour
sol = solve_ivp(cells, (0, 1), rho0, t_eval=t, max_step=ell / v)   # max_step: the light switches at t_red

blues = LinearSegmentedColormap.from_list('blues', ['#ffffff', '#58b1ff', '#0055A4', '#002447'])
fig, ax = plt.subplots(figsize=(3.88, 2.2))
im = ax.imshow(sol.y, origin='lower', aspect='auto', interpolation='nearest', cmap=blues,
               vmin=0, vmax=rho_jam, extent=[0, 60, 0, n * ell])
ax.axvline(60 * t_red, color='#666666', linestyle='--', lw=0.8)   # the light turns green
ax.grid(False)
ax.set(xlabel='time $t$ (min)', ylabel='position (km)', xticks=range(0, 61, 10))
fig.colorbar(im, ax=ax, label='density (cars/km)')
fig.savefig('ch03-ex-traffic-ctm.pdf')
