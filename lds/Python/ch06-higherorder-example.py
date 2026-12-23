# Python script of the textbook "Lectures on Dynamical Systems",
# by Francesco Bullo, https://fbullo.github.io/lds
# Copyright (c) 2023-2026 Francesco Bullo.  MIT License:
# https://opensource.org/license/mit

import matplotlib.pyplot as plt
import numpy as np
import control as ctrl


# Figure style of the book. Each figure is saved at its printed size: figsize is in inches
plt.rcParams.update({"text.usetex": True, "font.family": "serif", "font.serif": ["Computer Modern Roman"],
    "font.size": 9, "axes.titlesize": 9, "xtick.labelsize": 8, "ytick.labelsize": 8, "legend.fontsize": 8,
    "lines.linewidth": 1.5, "axes.linewidth": 0.6, "xtick.major.width": 0.6, "ytick.major.width": 0.6,
    "axes.grid": True, "grid.color": "#cccccc", "grid.linewidth": 0.5, "axes.axisbelow": True,
    "legend.framealpha": 1, "legend.edgecolor": "#cccccc", "legend.fancybox": False,
    "patch.linewidth": 0.5, "figure.constrained_layout.use": True})


# G(s) = 10(s + 1) / [s(s + 10)]
system = ctrl.TransferFunction([10, 10], [1, 10, 0])

time = np.linspace(0, 5, 800)
time, step_response = ctrl.step_response(system, T=time)

frequency = np.logspace(-2, 2, 800)
magnitude, phase, _ = ctrl.freqresp(system, frequency)
magnitude = np.squeeze(np.abs(magnitude))
phase = np.squeeze(phase) * 180 / np.pi


# Three panels, each with its name above it. The two Bode plots have the same frequency axis
fig, (step_ax, magnitude_ax, phase_ax) = plt.subplots(3, 1, figsize=(3.09, 2.97))

step_ax.plot(time, step_response, color="#0055A4")
step_ax.set_title(r"Step response")
step_ax.set_xlabel(r"time $t$ (s)"); step_ax.set_xlim(0, 5)
step_ax.set_ylabel(r"$y(t)$")

magnitude_ax.semilogx(frequency, 20 * np.log10(magnitude), color="#0055A4")
magnitude_ax.axvline(1, color="#a43e00", linestyle="--", linewidth=0.8)
magnitude_ax.axvline(10, color="#666666", linestyle="--", linewidth=0.8)
magnitude_ax.set_title(r"Bode magnitude")
magnitude_ax.set_ylabel(r"dB"); magnitude_ax.set_yticks([-20, 0, 20, 40])

phase_ax.semilogx(frequency, phase, color="#0055A4")
phase_ax.set_title(r"Bode phase")
phase_ax.set_xlabel(r"frequency $\omega$ (rad/s)")
phase_ax.set_ylabel(r"degrees"); phase_ax.set_yticks([-90, -60, -30]); phase_ax.set_ylim(-95, -25)
magnitude_ax.sharex(phase_ax); magnitude_ax.tick_params(labelbottom=False); phase_ax.set_xlim(0.01, 100)

fig.align_ylabels()
fig.savefig("ch06-higherorder-example.pdf")
plt.close(fig)
