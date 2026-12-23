# Python script of the textbook "Lectures on Dynamical Systems",
# by Francesco Bullo, https://fbullo.github.io/lds
# Copyright (c) 2023-2026 Francesco Bullo.  MIT License:
# https://opensource.org/license/mit

# Python libraries
import control as ctrl; import numpy as np; import matplotlib.pyplot as plt
# Figure style of the book. Each figure is saved at its printed size: figsize is in inches
plt.rcParams.update({"text.usetex": True, "font.family": "serif", "font.serif": ["Computer Modern Roman"],
    "font.size": 9, "axes.titlesize": 9, "xtick.labelsize": 8, "ytick.labelsize": 8, "legend.fontsize": 8,
    "lines.linewidth": 1.5, "axes.linewidth": 0.6, "xtick.major.width": 0.6, "ytick.major.width": 0.6,
    "axes.grid": True, "grid.color": "#cccccc", "grid.linewidth": 0.5, "axes.axisbelow": True,
    "legend.framealpha": 1, "legend.edgecolor": "#cccccc", "legend.fancybox": False,
    "patch.linewidth": 0.5, "figure.constrained_layout.use": True})

# Two systems with five poles and DC gain 1, their dominant-pole
# approximations, and their delayed dominant-pole approximations (Section
# 5.4): the delay T is the sum of the time constants of the fast poles.
oranges = ['#471b00', '#752d00', '#a43e00', '#d35000', '#ff6100', '#ff7f1a', '#ff9b56']


def draw_complex_plane_axes(ax, xrange=(-10, 2), yrange=(-6, 6)):
    """Complex plane axes with arrowheads at the ends"""
    ax.axhline(0, color='black', lw=0.6)
    ax.axvline(0, color='black', lw=0.6)
    ax.set_xlim(xrange)
    ax.set_ylim(yrange)
    ax.plot(1, 0, ">k", ms=3, transform=ax.get_yaxis_transform(), clip_on=False)
    ax.plot(0, 1, "^k", ms=3, transform=ax.get_xaxis_transform(), clip_on=False)
    ax.set_xticks([])
    ax.set_yticks([])


def unit_dc_gain(poles):
    """Transfer function with the given poles, no zeros and DC gain 1"""
    den = np.real(np.poly(poles))
    return ctrl.TransferFunction([den[-1]], den)


def delay(fast_poles):
    """Sum of the time constants of the fast poles: 1/p for a real pole -p,
    2 sigma/(sigma^2 + omega_d^2) for a pair -sigma +- i omega_d"""
    return float(np.real(np.sum(1 / -np.array(fast_poles, dtype=complex))))


def study(poles, dominant, gap_y, dominant_y, filename):
    fast = [p for p in poles if p not in dominant]
    T = delay(fast)
    t = np.linspace(0, 7, 1401)
    _, y = ctrl.step_response(unit_dc_gain(poles), t)
    _, y_dom = ctrl.step_response(unit_dc_gain(dominant), t)
    y_delayed = np.interp(t - T, t, y_dom, left=0.0)
    print(f"{filename}: T = {T:.3f}, largest error {np.max(np.abs(y - y_dom)):.2f}"
          f" without the delay, {np.max(np.abs(y - y_delayed)):.2f} with it")

    fig, ax = plt.subplots(figsize=(2.90, 2.0))
    ax.set_xlim((0, 7)); ax.set_ylim([0, 1.25])
    ax.plot(t, y_dom, color=oranges[3], linestyle='--', lw=1, label=r'$y_{\mathrm{dom}}(t)$')
    ax.plot(t, y_delayed, color=oranges[1], linestyle='-.', lw=2, label=r'$y_{\mathrm{dom}}(t-T)$')
    ax.plot(t, y, color='#0055A4', label='$y(t)$')
    ax.set_xlabel("time $t$")
    fig.legend(loc='outside upper center', ncol=3, borderaxespad=0, frameon=False, handlelength=3, columnspacing=1)

    # the delay, drawn where the two approximations cross the level 0.5
    t_half = np.interp(0.5, y_dom[: np.argmax(y_dom)], t[: np.argmax(y_dom)])
    ax.annotate('', xy=(t_half + T, 0.5), xytext=(t_half, 0.5),
                arrowprops=dict(arrowstyle='<->', color='black', lw=0.8, shrinkA=0, shrinkB=0))
    ax.text(t_half - 0.04, 0.52, r'$T$', ha='right', va='bottom')   # above the left end, clear of the curves

    # pole diagram, with the 5x gap between dominant and fast poles
    axins = ax.inset_axes([0.38, 0.05, 0.6, 0.5])
    draw_complex_plane_axes(axins)
    for p in poles:
        axins.plot(p.real, p.imag, 'x', ms=5, mew=1.2,
                   color=oranges[3] if p in dominant else '#0055A4')
    axins.axvline(x=-1, color='#666666', linestyle='--', linewidth=0.8)
    axins.axvline(x=-5, color='#666666', linestyle='--', linewidth=0.8)
    axins.annotate('', xy=(-1, gap_y), xytext=(-5, gap_y),
                   arrowprops=dict(arrowstyle='<->', color='#666666', lw=0.8, shrinkA=0, shrinkB=0))
    axins.text(-3, gap_y + 0.3, r'$5\times$', ha='center', va='bottom', fontsize=8)
    axins.text(-1.9, dominant_y, 'dominant pole' + ('s' if len(dominant) > 1 else ''), ha='right', va='center',
               fontsize=8, color='#cc4d00', bbox=dict(facecolor='white', edgecolor='none', pad=2))
    fig.savefig(filename)
    plt.close(fig)


study([-1, -5 + 5j, -5 - 5j, -7, -9], [-1], gap_y=-3, dominant_y=2.4,
      filename="ch05-higherorder-delay-onepole.pdf")
study([-1 + 2j, -1 - 2j, -5, -7, -9], [-1 + 2j, -1 - 2j], gap_y=-4, dominant_y=3.2,
      filename="ch05-higherorder-delay-twopoles.pdf")
