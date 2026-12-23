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

# Toggle switch dynamics
def toggle_switch(t, Y, alpha1, alpha2, n1, n2, beta):
    u, v = Y
    dudt = alpha1 / (1 + v**n1) - beta * u
    dvdt = alpha2 / (1 + u**n2) - beta * v
    return [dudt, dvdt]
# Parameters
alpha1, alpha2 = 1.0, 1.0  # production rates
n1 = 3.53; n2 = 3.55       # Hill coefficients
beta = 0.5                 # degradation rate
params = (alpha1, alpha2, n1, n2, beta)
# Initial conditions: [u0, v0] and Time array
initial_conditions = [ [0.35, 1.1],  [.9, 0.5],  [1, 2], [2.5, 1] ]
t = np.linspace(0, 10, 1000); plt.figure(figsize=(3.16, 1.7))

# Solve and plot for each initial condition
colors = ['#0055A4', '#006CD4', '#a43e00', 'black']
for idx, ic in enumerate(initial_conditions):
    Y = solve_ivp(toggle_switch, (0, 10), ic, t_eval=t, args=params).y
    u, v = Y; plt.plot(t, u, color=colors[idx], label=f'$({ic[0]}, {ic[1]})$')
    plt.plot(t, v, '--', color=colors[idx])

# Annotate the plot and save to PDF
plt.ylabel(r'\begin{tabular}{c}$u(t)$ solid\\ $v(t)$ dashed\end{tabular}')
plt.legend(loc='center right', bbox_to_anchor=(1, 0.46), ncol=2, title='$(u_0, v_0)$', handlelength=1.5, columnspacing=1, borderpad=0.3)
plt.xlabel('time $t$'); plt.xlim(0, 10); plt.ylim(0, 2.25)
plt.savefig("ch01-toggle-switch.pdf")

# Phase portrait
u, v = np.meshgrid(np.linspace(0, 4, 20), np.linspace(0, 3, 20))
du, dv = toggle_switch(0, [u, v], alpha1, alpha2, n1, n2, beta)
magnitude = np.sqrt(du**2 + dv**2); plt.figure(figsize=(3.16, 1.7));
plt.streamplot(u, v, du, dv, density=.75, color='#0085ff', linewidth=0.3*magnitude, broken_streamlines=False, arrowsize=0.5)
for idx, ic in enumerate(initial_conditions):
    Y = solve_ivp(toggle_switch, (0, 10), ic, t_eval=t, args=params).y
    plt.plot(Y[0], Y[1], color=colors[idx], lw=1)
eq_points = np.array([[1., 1.], [0.17, 2.], [2., 0.17]])
plt.scatter(eq_points[:, 0], eq_points[:, 1], color='black', s=6, zorder=5)
plt.xlabel('$u$'); plt.ylabel('$v$'); plt.xlim(0, 4); plt.ylim(0, 3)
plt.savefig("ch01-toggle-switch-phase.pdf")
