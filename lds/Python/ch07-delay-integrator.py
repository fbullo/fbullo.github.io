# Python script of the textbook "Lectures on Dynamical Systems",
# by Francesco Bullo, https://fbullo.github.io/lds
# Copyright (c) 2023-2026 Francesco Bullo.  MIT License:
# https://opensource.org/license/mit

# Python libraries
import numpy as np; import matplotlib.pyplot as plt
# Figure style of the book. Each figure is saved at its printed size: figsize is in inches
plt.rcParams.update({"text.usetex": True, "font.family": "serif", "font.serif": ["Computer Modern Roman"],
    "font.size": 9, "axes.titlesize": 9, "xtick.labelsize": 8, "ytick.labelsize": 8, "legend.fontsize": 8,
    "lines.linewidth": 1.5, "axes.linewidth": 0.6, "xtick.major.width": 0.6, "ytick.major.width": 0.6,
    "axes.grid": True, "grid.color": "#cccccc", "grid.linewidth": 0.5, "axes.axisbelow": True,
    "legend.framealpha": 1, "legend.edgecolor": "#cccccc", "legend.fancybox": False,
    "patch.linewidth": 0.5, "figure.constrained_layout.use": True})

# An integrator with delayed negative feedback (Section "A delay in the loop
# limits the gain", Chapter 7): x'(t) = kP (r(t-T) - x(t-T)), with a
# unit step r and x = 0 before time 0.  Simulated by the method of steps with
# a history buffer (forward Euler), as in Section "Systems with delays".  The
# loop is stable if and only if kP T < pi/2; near that value the response
# oscillates with period close to 4T.

T, h = 1.0, 1e-3                       # delay and time step
m = round(T / h)                       # the delay, in steps
t = np.arange(0, 30 * T, h)


def step_response(kp):
    """x' = kP (r(t-T) - x(t-T)), unit step r, x = 0 before time 0."""
    x = np.zeros(len(t))
    for k in range(len(t) - 1):
        r_delayed = 1.0 if k >= m else 0.0             # r(t - T)
        x_delayed = x[k - m] if k >= m else 0.0        # x(t - T)
        x[k + 1] = x[k] + h * kp * (r_delayed - x_delayed)
    return x


def upward_crossings(x):
    """Times at which x crosses the final value 1 upward."""
    up = np.where((x[:-1] < 1) & (x[1:] >= 1))[0]
    return t[up]


fig, axes = plt.subplots(2, 2, figsize=(6.44, 2.67), sharex=True)
cases = [(0.3, "no oscillation"), (1.0, "decaying oscillation"),
         (1.5, r"ringing, period close to $4T$"), (1.7, "growing oscillation")]
for ax, (kpT, what) in zip(axes.flat, cases):
    x = step_response(kpT / T)
    crossings = upward_crossings(x)
    period = np.mean(np.diff(crossings)) if len(crossings) > 2 else np.inf
    print(f"kP T = {kpT:.1f}:  period of the oscillation {period:.2f} T")
    ax.axhline(1, color='#666666', ls='--', lw=0.8)
    ax.plot(t, x, color='#0055A4', lw=1.2)
    ax.set_title(rf"$k_{{\mathrm{{P}}}}T={kpT:g}$: {what}")
    if kpT == 1.5:                      # mark one period
        t1, t2 = crossings[2], crossings[3]
        ax.annotate("", xy=(t2, 2.0), xytext=(t1, 2.0),
                    arrowprops=dict(arrowstyle='<->', color='#d35000', lw=1, shrinkA=0, shrinkB=0))
        ax.text((t1 + t2) / 2, 2.08, rf"${t2 - t1:.2f}\,T$", color='#a43e00', ha='center', va='bottom', fontsize=8,
                bbox=dict(facecolor='white', edgecolor='none', pad=1))
    ax.set_ylim((-4.5, 6.5) if kpT == 1.7 else (-0.2, 2.5))
    ax.set_yticks([-4, -2, 0, 2, 4, 6] if kpT == 1.7 else [0, 1, 2])
for ax in axes[1]:
    ax.set_xlabel(r"time $t$ (with $T=1$)")
    ax.set_xlim(0, 30); ax.set_xticks([0, 10, 20, 30])
for ax in axes[:, 0]:
    ax.set_ylabel(r"$x(t)$")
fig.align_ylabels()
fig.savefig("ch07-delay-integrator.pdf")
