# Python script of the textbook "Lectures on Dynamical Systems",
# by Francesco Bullo, https://fbullo.github.io/lds
# Copyright (c) 2023-2026 Francesco Bullo.  MIT License:
# https://opensource.org/license/mit

# Python libraries
from math import factorial; import numpy as np; import matplotlib.pyplot as plt
# Figure style of the book. Each figure is saved at its printed size: figsize is in inches
plt.rcParams.update({"text.usetex": True, "font.family": "serif", "font.serif": ["Computer Modern Roman"],
    "font.size": 9, "axes.titlesize": 9, "xtick.labelsize": 8, "ytick.labelsize": 8, "legend.fontsize": 8,
    "lines.linewidth": 1.5, "axes.linewidth": 0.6, "xtick.major.width": 0.6, "ytick.major.width": 0.6,
    "axes.grid": True, "grid.color": "#cccccc", "grid.linewidth": 0.5, "axes.axisbelow": True,
    "legend.framealpha": 1, "legend.edgecolor": "#cccccc", "legend.fancybox": False,
    "patch.linewidth": 0.5, "figure.constrained_layout.use": True})

# A chain of n equal tanks (Exercise "A cascade of equal tanks", Chapter 5).
# The chain has transfer function 1/(1 + sT/n)^n and impulse response
# g_n(t) = (n/T)^n t^(n-1) exp(-n t/T)/(n-1)!.  Left: impulse responses for
# several n; as n grows, they approach an impulse at t = T.  Right: for n = 8,
# the impulse response and that of the first-order plus time delay (FOPTD)
# model exp(-(T - tau) s)/(tau s + 1) with tau = T/sqrt(n).

T = 1.0                              # total time constant of the chain
t = np.linspace(0, 3 * T, 3001)


def impulse_response(n):
    """Impulse response g_n(t) of the chain of n tanks."""
    return (n / T)**n * t**(n - 1) * np.exp(-n * t / T) / factorial(n - 1)


def foptd_impulse_response(tau, delay):
    """Impulse response of exp(-delay s)/(tau s + 1)."""
    return np.where(t >= delay, np.exp(-np.maximum(t - delay, 0) / tau) / tau, 0.0)


fig, (ax1, ax2) = plt.subplots(1, 2, figsize=(6.44, 2.2))

# left: as n grows, the impulse responses approach an impulse at t = T
blues = ['#0085ff', '#006CD4', '#0055A4', '#003c76', '#002447', 'black']
for n, color in zip([1, 2, 4, 8, 16, 32], blues):
    g = impulse_response(n)
    print(f"n = {n:2d}:  peak {g.max():.3f} at t = {t[np.argmax(g)]:.3f}")
    ax1.plot(t, g, color=color, lw=1.5, label=f"$n={n}$")
ax1.annotate("", xy=(T, 2.85), xytext=(T, 0),
             arrowprops=dict(arrowstyle='-|>', color='#d35000', lw=1.5, ls='--',
                             mutation_scale=10, shrinkA=0, shrinkB=0))
ax1.plot([], [], '--', color='#d35000', lw=1.5, label=r"impulse at $t=T$")

# right: n = 8 and the FOPTD model with the same area, mean and width
n = 8
tau = T / np.sqrt(n)
g8, gf = impulse_response(n), foptd_impulse_response(tau, T - tau)
print(f"n = 8: tau = {tau:.3f}, delay = {T - tau:.3f}, FOPTD peak {1 / tau:.3f}")
ax2.plot(t, g8, color='#003c76', lw=2.5, label=r"$n=8$ tanks")
ax2.plot(t, gf, color='#d35000', lw=1.5, label=r"FOPTD, $\tau=T/\sqrt{n}$")
ax2.axvline(T - tau, color='#666666', ls=':', lw=1)
ax2.annotate("delay\n$T-\\tau$", xy=(T - tau, 1.6), xytext=(T - tau - 0.06, 1.6), ha='right', va='center',
             bbox=dict(facecolor='white', edgecolor='none', pad=1))

for ax in (ax1, ax2):
    ax.set_xlabel(r"time $t$ (with $T=1$)"); ax.set_ylabel(r"$y_{\mathrm{impulse}}(t)$")
    ax.set_xlim(0, 3 * T); ax.set_ylim(0, 3.0)
ax1.legend(loc='upper right')
ax2.legend(loc='upper right')
fig.savefig("ch05-ex-tanks-in-series-impulse.pdf")
