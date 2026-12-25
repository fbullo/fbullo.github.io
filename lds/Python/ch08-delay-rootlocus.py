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
import control as ctrl
from scipy.optimize import linear_sum_assignment

# Fixed Padé orders
FIXED_ORDERS = [1, 2, 3, 4]

# Fixed vertical range; the horizontal range follows from the equal scales of the two axes
YLIM = (-7, 7)

# Constants (set directly here instead of using arguments); the same values
# as the caption of this figure and as ch08-delay-stepresponse.py (2026-09-24)
tau = 0.3      # Time constant tau (>0)
T = 1.0        # Delay T (>0)

BROWN = '#a43e00'   # 4.5:1 also on the shaded half-plane
BLUE = '#0055A4'
# Gains at which the arrows are drawn, for each Padé order
ALL = lambda s: True
ARROWS = {1: [(0.9, ALL), (6.4, lambda s: s.real > 10)],
          2: [(0.6, ALL)],
          3: [(0.6, ALL), (0.2, lambda s: abs(s.imag) > 4)],
          4: [(0.6, ALL), (0.2, lambda s: s.real < -8)]}
LABEL_OFFSET = {1: (3, 3), 2: (3, 3), 3: (4, -3), 4: (3, 2)}

def critical_gain(G, Kmax=50.0):
    """Smallest K>0 at which a root of den + K num reaches the imaginary axis."""
    num, den = G.num[0][0], G.den[0][0]
    top = lambda K: np.max(np.roots(np.polyadd(den, K*np.asarray(num))).real)
    lo, hi = 0.0, Kmax
    for _ in range(200):
        mid = 0.5*(lo + hi)
        lo, hi = (mid, hi) if top(mid) < 0 else (lo, mid)
    roots = np.roots(np.polyadd(den, hi*np.asarray(num)))
    return hi, roots[np.abs(roots.real) < 1e-6]

def root_locus(G):
    """Roots of den + K num for K from 0 to 1e6, one column per branch.  The gains
    are dense and include those at which two branches meet, so that the curves are smooth."""
    num, den = np.poly1d(G.num[0][0]), np.poly1d(G.den[0][0])
    s = (num.deriv()*den - num*den.deriv()).roots          # dK/ds = 0 for K = -den/num
    meet = np.array([-(den(z)/num(z)).real for z in s if abs((den(z)/num(z)).imag) < 1e-6])
    gains = np.sort(np.concatenate(([0], np.geomspace(1e-5, 1e6, 8000), meet[meet > 0])))
    loci = [den.roots.astype(complex)]
    for K in gains[1:]:                    # match each root with the closest root at the previous gain
        roots = (den + K*num).roots
        loci.append(roots[linear_sum_assignment(abs(loci[-1][:, None] - roots[None, :]))[1]])
    return np.array(loci)

def shade_unstable(ax):
    """Shade the unstable half-plane Re(s) > 0, up to the right end of the plot.
    Call after the last set_xlim."""
    ax.axvspan(0, ax.get_xlim()[1], color="#f9eadf", lw=0, zorder=0)

def direction_arrows(ax, G, marks, color):
    """Arrowheads in the direction of increasing gain k.  Each mark is (k, test): the arrow
    is drawn at the closed-loop poles s for that gain k that satisfy test(s)."""
    num, den = np.poly1d(G.num[0][0]), np.poly1d(G.den[0][0])
    for k, test in marks:
        for s in (den + k*num).roots:
            if test(s):
                ds = -num(s) / (den.deriv()(s) + k*num.deriv()(s))      # ds/dk
                e = s + 1e-2*ds/abs(ds)
                ax.annotate("", xy=(e.real, e.imag), xytext=(s.real, s.imag), zorder=4,
                            arrowprops=dict(arrowstyle="-|>", color=color, lw=0.8, mutation_scale=7,
                                            shrinkA=0, shrinkB=0))

def make_open_loop(tau: float, T: float, order: int):
    """Build open-loop transfer function G0(s)*Padé(order)(s) (without gain K)."""
    G0 = ctrl.tf([1.0], [tau, 1.0])        # 1/(tau s + 1)
    numD, denD = ctrl.pade(T, order)       # Padé for e^{-sT}
    D = ctrl.tf(numD, denD)
    return G0 * D

def plot_and_save_root_locus(G: ctrl.TransferFunction, order: int):
    fig, ax = plt.subplots(figsize=(2.59, 1.48))

    # Branches of the root locus, open-loop poles (crosses) and zeros (circles)
    loci, poles, zeros = root_locus(G), G.poles(), G.zeros()
    ax.plot(loci.real, loci.imag, color=BLUE, lw=1)
    direction_arrows(ax, G, ARROWS[order], BLUE)
    ax.plot(poles.real, poles.imag, 'x', color=BLUE, ms=5, mew=1)
    ax.plot(zeros.real, zeros.imag, 'o', color=BLUE, ms=4, mew=1, mfc='none')
    ax.axvline(0.0, color='k', lw=0.6, zorder=1.5)   # under the locus
    ax.axhline(0.0, color='k', lw=0.6, zorder=1.5)

    # Mark where the locus crosses the imaginary axis
    Kc, sc = critical_gain(G)
    ax.plot(sc.real, sc.imag, 'o', color=BROWN, ms=4, zorder=5)
    yc = np.max(np.abs(sc.imag))
    dx, dy = LABEL_OFFSET[order]           # in points, chosen where the label covers no branch
    ax.annotate(rf'$k={Kc:.2f}$', xy=(0, yc), xytext=(dx, dy), textcoords='offset points', color=BROWN,
                ha='left' if dx > 0 else 'right', va='bottom' if dy > 0 else 'top')

    ax.set_xlim(-15, 15); ax.set_ylim(YLIM)   # the horizontal range is set again below
    ax.set_xticks(range(-10, 11, 10)); ax.set_yticks(range(-5, 6, 5))
    ax.set_xlabel(r'$\mathrm{Re}(s)$')
    ax.set_ylabel(r'$\mathrm{Im}(s)$')

    ordinals = {
        1: "first-order",
        2: "second-order",
        3: "third-order",
        4: "fourth-order",
    }
    ax.set_title(ordinals.get(order, f"{order}th-order") + " Padé approximant")

    # Equal scales on the two axes, as in the root-locus plots of python-control
    fig.canvas.draw()                      # places the axes in the figure
    box = ax.get_window_extent()
    half_width = (YLIM[1] - YLIM[0]) / 2 * box.width / box.height
    ax.set_xlim(-half_width, half_width)
    shade_unstable(ax)

    pdf_name = f'ch08-delay-rootlocus-pade{order}.pdf'
    plt.savefig(pdf_name)
    plt.close()
    print(f'Saved: {pdf_name}')

# The former "hack" flipped the numerator sign for odd orders; that plots
# the locus of 1 - K G(s) = 0, not of 1 + K G(s) = 0. python-control 0.10
# needs no workaround (checked 2026-09-24 against the crossing gains).
for order in FIXED_ORDERS:
    G_ol = make_open_loop(tau, T, order)
    plot_and_save_root_locus(G_ol, order)
    print(G_ol)
