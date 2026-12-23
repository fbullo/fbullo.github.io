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

# A chain of n equal tanks (Exercise "A chain of equal tanks", Chapter 5).
# Each tank satisfies (T/n) dw_i/dt = w_{i-1} - w_i, so the chain has transfer
# function 1/(1 + sT/n)^n.  Left: unit step responses for several n, with
# their 10%-90% rise times; as n grows, they approach the unit step delayed by
# T.  Right: for n = 8, the step response and that of the first-order plus
# time delay (FOPTD) model exp(-(T - tau) s)/(tau s + 1) with tau = T/sqrt(n).

T = 1.0                              # total time constant of the chain
t = np.linspace(0, 3 * T, 3001)


def step_response(n):
    """Outflow w_n(t) of the last tank: unit step inflow, empty tanks."""
    def chain(t, w):
        return (n / T) * (np.concatenate(([1.0], w[:-1])) - w)
    sol = solve_ivp(chain, (t[0], t[-1]), np.zeros(n), t_eval=t, rtol=1e-8, atol=1e-10)
    return sol.y[-1]


def rise_time(y):
    """10%-90% rise time of an increasing step response with final value 1."""
    return np.interp(0.9, y, t) - np.interp(0.1, y, t)


def foptd_step_response(tau, delay):
    """Unit step response of exp(-delay s)/(tau s + 1)."""
    return np.where(t >= delay, 1 - np.exp(-np.maximum(t - delay, 0) / tau), 0.0)


fig, (ax1, ax2) = plt.subplots(1, 2, figsize=(6.44, 2.2))

# left: the chain approaches the time delay T as n grows
blues = ['#0085ff', '#006CD4', '#0055A4', '#003c76', '#002447', 'black']
for n, color in zip([1, 2, 4, 8, 16, 32], blues):
    y = step_response(n)
    tr = rise_time(y)
    print(f"n = {n:2d}:  rise time {tr:.3f},  sqrt(n) * rise time {np.sqrt(n) * tr:.3f}")
    ax1.plot(t, y, color=color, lw=1.5, label=f"$n={n}$")
ax1.plot(t, np.where(t >= T, 1.0, 0.0), '--', color='#d35000', lw=1.5, label=r"delay $T$")

# right: n = 8 and the FOPTD model with the same area and the same width
n = 8
tau = T / np.sqrt(n)
y8, yf = step_response(n), foptd_step_response(tau, T - tau)
print(f"n = 8: tau = {tau:.3f}, delay = {T - tau:.3f}, maximum difference {np.max(np.abs(yf - y8)):.3f}")
ax2.plot(t, y8, color='#003c76', lw=2.5, label=r"$n=8$ tanks")
ax2.plot(t, yf, color='#d35000', lw=1.5, label=r"FOPTD, $\tau=T/\sqrt{n}$")
ax2.axvline(T - tau, color='#666666', ls=':', lw=1)
ax2.annotate("delay\n$T-\\tau$", xy=(T - tau, 0.62), xytext=(T - tau - 0.06, 0.62), ha='right', va='center',
             bbox=dict(facecolor='white', edgecolor='none', pad=1))

for ax in (ax1, ax2):
    ax.set_xlabel(r"time $t$ (with $T=1$)"); ax.set_ylabel("$y(t)$")
    ax.set_xlim(0, 3 * T); ax.set_ylim(0, 1.08)
ax1.legend(loc='lower right', ncol=2, columnspacing=1)
ax2.legend(loc='lower right')
fig.savefig("ch05-ex-tanks-in-series.pdf")
