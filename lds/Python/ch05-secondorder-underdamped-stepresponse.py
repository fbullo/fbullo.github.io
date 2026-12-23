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

# Define the requested colors from darker to lighter shades
oranges = ['#471b00', '#752d00', '#a43e00', '#d35000', '#ff6100', '#ff7f1a', '#ff9b56']

def plot_second_order(zeta, filename):
    wn = 1.0
    wd = wn * np.sqrt(1 - zeta**2)
    phi = np.arctan(np.sqrt(1 - zeta**2) / zeta)

    # Metrics
    T_rise_0_100 = (np.pi - phi) / wd          # first time y(t) reaches 1
    T_peak = np.pi / wd                        # first peak
    M_percent = np.exp(-zeta * np.pi / np.sqrt(1 - zeta**2)) * 100.0
    T_settling_5 = 3.0 / (zeta * wn)           # ~5% settling time approximation

    # Time grid
    t = np.linspace(0, 12, 2000)

    # Step response of 2nd-order underdamped system with unit DC gain
    A = 1 / np.sqrt(1 - zeta**2)
    y = 1 - A * np.exp(-zeta * wn * t) * np.sin(wd * t + phi)

    # Plot
    fig, ax = plt.subplots(figsize=(2.59, 1.82))   # printed 1.1 times larger in Chapter 5
    ax.plot(t, y, color='#0055A4')
    ax.axhline(1.0, linestyle="--", linewidth=0.8, color="#666666")

    ax.set_xlim(0, 12)
    ax.set_xticks(np.arange(0, 13, 2))
    ax.set_xlabel("time $t$")
    ax.set_ylabel("$y(t)$")

    ax.set_ylim(0, 1.45)
    ax.set_yticks([0, 0.5, 1.0, 1.25])

    y_peak = 1 + M_percent / 100.0
    # Each label sits at the time it marks (the legend gives the full names): above the point
    # where the curve leaves room, beside the dotted marker otherwise.
    if zeta >= 0.7:
        rise_label_position = (T_rise_0_100 - 0.2, 1.10, "center", "bottom")
        peak_label_position = (T_peak, 1.10, "left", "bottom")
        settling_label_position = (T_settling_5 - 0.15, 0.2, "right", "center")
    else:
        rise_label_position = (T_rise_0_100, 0.45, "center", "top")
        peak_label_position = (T_peak, y_peak + 0.03, "center", "bottom")
        settling_label_position = (T_settling_5, 1.08, "center", "bottom")
    white = dict(facecolor="white", edgecolor="none", pad=1)  # masks the dotted marker behind the label

    # ----- Trise -----
    # Vertical marker for T_{rise,0%-100%} (stop at y=1.0) and dot at (T_{rise,0%-100%}, 1.0)
    trise_vline, = ax.plot([T_rise_0_100, T_rise_0_100], [0, 1.0], linestyle=":", linewidth=1, color=oranges[0],
                           label=f"$T_{{\\mathrm{{rise,0\\%-100\\%}}}} = {T_rise_0_100:0.2f}$")
    ax.plot(T_rise_0_100, 1.0, 'o', color=oranges[0], ms=2.5)
    ax.text(*rise_label_position[:2], "$T_{\\mathrm{rise}}$",
            ha=rise_label_position[2], va=rise_label_position[3], color=oranges[0], bbox=white)

    # ----- Tpeak -----
    # Vertical marker for Tpeak (stop at overshoot value) and dot at (Tpeak, y_peak)
    tpeak_vline, = ax.plot([T_peak, T_peak], [0, y_peak], linestyle=":", linewidth=1, color=oranges[2],
                           label=f"$T_{{\\mathrm{{peak}}}} = {T_peak:0.2f}$")
    ax.plot(T_peak, y_peak, 'o', color=oranges[2], ms=2.5)
    ax.text(*peak_label_position[:2], "$T_{\\mathrm{peak}}$",
            ha=peak_label_position[2], va=peak_label_position[3], color=oranges[2], bbox=white)
    # Horizontal segment from overshoot point back to vertical axis
    ax.plot([0, T_peak], [y_peak, y_peak], linestyle="--", linewidth=1, color=oranges[2])

    # ----- Tsettling -----
    # Vertical marker for T_{settling 5%} (stop at y=1.0) and dot at (T_{settling 5%}, 1.0)
    tsettle_vline, = ax.plot([T_settling_5, T_settling_5], [0, 1.0], linestyle=":", linewidth=1, color=oranges[4],
                             label=f"$T_{{\\mathrm{{settling\\ 5\\%}}}} = {T_settling_5:0.2f}$")
    ax.plot(T_settling_5, 1.0, 'o', color=oranges[4], ms=2.5)
    ax.text(*settling_label_position[:2], "$T_{\\mathrm{settling}}$", ha=settling_label_position[2],
            va=settling_label_position[3], color='#a43e00', bbox=white)  # text: 4.5:1 also on the band

    # Settling band from 0.95 to 1.05, to the right of T_{settling 5%}
    ax.hlines([0.95, 1.05], xmin=T_settling_5, xmax=12, linestyle="--", linewidth=1, color=oranges[4])
    ax.fill_betweenx([0.95, 1.05], T_settling_5, 12, color=oranges[4], alpha=0.1)

    # The parameters, in the empty lower right corner
    ax.text(0.97, 0.05, f"$\\omega_{{\\mathrm{{n}}}}=1$\n$\\zeta={zeta:.1f}$", transform=ax.transAxes, ha='right',
            va='bottom', multialignment='center', fontsize=8,
            bbox=dict(facecolor='white', edgecolor='#cccccc', linewidth=0.5, pad=2))

    # Legend above the plot with the four values, the overshoot as a text-only entry
    dummy_line, = ax.plot([], [], alpha=0, label=f"$M_{{\\mathrm{{percent}}}} = {M_percent:0.1f}\\%$")
    fig.legend(handles=[trise_vline, tpeak_vline, tsettle_vline, dummy_line], loc='outside upper center',
               ncol=2, borderaxespad=0, frameon=False, handlelength=1.2, columnspacing=1)

    plt.savefig(filename)
    plt.close(fig)

# ---- Generate both figures ----
plot_second_order(0.40, "ch05-secondorder-underdamped-stepresponse-40.pdf")
plot_second_order(0.80, "ch05-secondorder-underdamped-stepresponse-80.pdf")
