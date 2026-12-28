# Python script of the textbook "Lectures on Neural Dynamics",
# by Francesco Bullo, https://fbullo.github.io/lnd

"""Regimes of the ring model with the kernel w(theta) = J0 + J1 cos(theta), rectified linear units
and a positive constant input, in the plane of the two kernel parameters.
Region 1 (J0 < 1, J1 < 2): the constant profile is globally exponentially stable.
Region 2 (J1 > 2, J0 below the boundary curve): a ring of equilibria exists; the script checks on a grid
that the 2 x 2 Jacobian of the planar system is Hurwitz in this region.
Region 3: no stable equilibrium profile (no equilibrium profile, or only the unstable constant profile).
Output: ring-model-regimes.pdf, written beside this script."""
import os
import numpy as np
import matplotlib.pyplot as plt
from scipy.optimize import brentq

plt.rcParams.update({"text.usetex": True, "font.family": "serif", "font.serif": ["Computer Modern Roman"],
                     "text.latex.preamble": r"\usepackage{amsmath,amssymb,amsfonts}",
                     "font.size": 10, "axes.labelsize": 10, "xtick.labelsize": 9, "ytick.labelsize": 9})
BLUE, ORANGE, GRAY = "#006CD4", "#d35000", "#4d4d4d"
FILLBLUE, FILLORANGE, FILLGRAY = "#cfe6ff", "#ffe0cc", "#e6e6e6"
OUTDIR = os.path.dirname(os.path.abspath(__file__))

def halfwidth(J1):          # solution of J1/(2 pi) (a - sin(2a)/2) = 1, for J1 > 2
    return brentq(lambda a: J1/(2*np.pi)*(a - 0.5*np.sin(2*a)) - 1.0, 1e-9, np.pi - 1e-9)
def J0max(J1):              # a ring exists if and only if J0 < J0max(J1)
    a = halfwidth(J1); return -np.pi*np.cos(a)/(np.sin(a) - a*np.cos(a))
def jacobian(J0, J1):       # Jacobian of the planar system at the ring, for unit input
    a = halfwidth(J1)
    return np.array([[-1 + J0*a/np.pi, J0*np.sin(a)/np.pi], [J1*np.sin(a)/np.pi, -1 + J1*(a + 0.5*np.sin(2*a))/(2*np.pi)]])

J0lo, J0hi, J1lo, J1hi = -10.0, 3.0, 0.0, 12.0
J1s = np.linspace(2.0 + 1e-6, J1hi, 400); bnd = np.array([J0max(v) for v in J1s])

# numerical check: the Jacobian is Hurwitz at each grid point of region 2
worst = -np.inf
for J1 in np.linspace(2.02, J1hi, 120):
    for J0 in np.linspace(J0lo, J0max(J1) - 0.02, 120):
        worst = max(worst, np.linalg.eigvals(jacobian(J0, J1)).real.max())
print(f"largest real part of the eigenvalues of the Jacobian over region 2: {worst:.4f}")
assert worst < 0

fig, ax = plt.subplots(figsize=(3.6, 2.9))
ax.fill([J0lo, 1, 1, J0lo], [J1lo, J1lo, 2, 2], color=FILLBLUE, linewidth=0)
ax.fill([1, J0hi, J0hi, 1], [J1lo, J1lo, 2, 2], color=FILLGRAY, linewidth=0)
ax.fill_betweenx(J1s, J0lo, np.maximum(bnd, J0lo), color=FILLORANGE, linewidth=0)
ax.fill_betweenx(J1s, np.maximum(bnd, J0lo), J0hi, color=FILLGRAY, linewidth=0)
ax.plot([J0lo, 1], [2, 2], color=GRAY, linewidth=1.0); ax.plot([1, 1], [J1lo, 2], color=GRAY, linewidth=1.0)
ax.plot(bnd[bnd >= J0lo], J1s[bnd >= J0lo], color=GRAY, linewidth=1.0)
ax.plot([-6], [8], "o", color=GRAY, markersize=4)
ax.text(-5.4, 0.95, r"constant profile" "\n" r"globally stable", ha="center", va="center", color="#002447", linespacing=1.15)
ax.text(-6.6, 4.6, r"ring of" "\n" r"equilibria", ha="center", va="center", color="#752d00", linespacing=1.15)
ax.text(0.35, 8.4, r"no stable" "\n" r"equilibrium" "\n" r"profile", ha="center", va="center", color="#1a1a1a", linespacing=1.15)
ax.set_xlim(J0lo, J0hi); ax.set_ylim(J1lo, J1hi); ax.set_xticks([-10, -8, -6, -4, -2, 0, 1, 2]); ax.set_yticks([0, 2, 4, 6, 8, 10, 12])
ax.set_xlabel(r"uniform coupling $J_0$", labelpad=2); ax.set_ylabel(r"tuned coupling $J_1$", labelpad=2)
fig.subplots_adjust(left=0.13, right=0.98, bottom=0.15, top=0.98)
fig.savefig(os.path.join(OUTDIR, "ring-model-regimes.pdf"))
