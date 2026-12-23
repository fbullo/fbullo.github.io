# Python script of the textbook "Lectures on Dynamical Systems",
# by Francesco Bullo, https://fbullo.github.io/lds
# Copyright (c) 2023-2026 Francesco Bullo.  MIT License:
# https://opensource.org/license/mit

# Python libraries
import numpy as np; import matplotlib.pyplot as plt; import control as ctrl
# Figure style of the book. Each figure is saved at its printed size: figsize is in inches
plt.rcParams.update({"text.usetex": True, "font.family": "serif", "font.serif": ["Computer Modern Roman"],
    "font.size": 9, "axes.titlesize": 9, "xtick.labelsize": 8, "ytick.labelsize": 8, "legend.fontsize": 8,
    "lines.linewidth": 1.5, "axes.linewidth": 0.6, "xtick.major.width": 0.6, "ytick.major.width": 0.6,
    "axes.grid": True, "grid.color": "#cccccc", "grid.linewidth": 0.5, "axes.axisbelow": True,
    "legend.framealpha": 1, "legend.edgecolor": "#cccccc", "legend.fancybox": False,
    "patch.linewidth": 0.5, "figure.constrained_layout.use": True})
from scipy.integrate import solve_ivp

# First-order system tau*xdot + x = u, unit step input u = 1, x(0) = 0
tau = 2.0; t = np.linspace(0, 10, 201)
def model(t, x, tau):
    return (-x + 1) / tau

# Step response computed twice: by SciPy from the differential equation
x_ode = solve_ivp(model, (0, 10), [0.0], t_eval=t, args=(tau,),
                  rtol=1e-8, atol=1e-10).y[0]
# and by python-control from the transfer function 1/(tau s + 1)
G = ctrl.TransferFunction([1], [tau, 1])
t_tf, x_tf = ctrl.step_response(G, T=t)

# Check against the analytic solution 1 - exp(-t/tau)
x_exact = 1 - np.exp(-t / tau)
print("max error, solve_ivp:", np.max(np.abs(x_ode - x_exact)))
print("max error, control:  ", np.max(np.abs(x_tf - x_exact)))

# Plot both responses on one figure and save it
plt.figure(figsize=(3.06, 1.67))
plt.plot(t, x_ode, color='#0055A4', linewidth=2.5, label=r'\texttt{solve\_ivp}')
plt.plot(t_tf, x_tf, '--', color='#d35000', label=r'\texttt{step\_response}')
plt.xlabel(r'time $t$ (s)'); plt.ylabel(r'state $x(t)$'); plt.legend(loc='lower right')
plt.xlim(0, 10); plt.ylim(0, 1.05); plt.yticks([0, 0.2, 0.4, 0.6, 0.8, 1])
plt.savefig("appA-toolbox.pdf")
