# Python script of the textbook "Lectures on Neural Dynamics",
# by Francesco Bullo, https://fbullo.github.io/lnd

"""Tangent cones of a convex set at a smooth boundary point and at a corner.

For Section sec:Nagumo of Chapter chp:nonlinear, figure fig:tangent-cones,
placed after the definition of the tangent cone

    C_S(x) = { z in R^n : liminf_{h->0+} dist(x+hz,S)/h = 0 } .

The set drawn is the half disk

    S = { x in R^2 : ||x||_2 <= 1 } intersect { x in R^2 : x_2 >= 0 } ,

which is convex, has a smooth boundary point x on the circular arc and a
corner y where the arc meets the chord.  The two tangent cones are the two
shapes the definition can produce on a convex set:

    at the smooth point x, one constraint is active and C_S(x) is a HALF-PLANE,
    bounded by the tangent line to the arc;
    at the corner y, both constraints are active and C_S(y) is a WEDGE,
    here the right angle {z : z_1 <= 0, z_2 >= 0}.

At each point three directions are drawn: one pointing strictly inward and one
tangent, both admissible, and one pointing outward, inadmissible.  Nagumo's
Theorem asks the vector field to lie in the cone at every boundary point, so
the first two are allowed values of F and the third is not.  The outward
vector at the corner is chosen to violate only the circular constraint while
still satisfying the chord constraint, which is the point the text makes about
a vertex of the hypercube: at a corner, one active condition is not enough.

Sizing.  The plotting limits are computed from the geometry and the axes fills
the figure, so the output carries no white margin.  The figure width is then
calibrated so that the saved PDF is exactly the width at which the book prints
it, 0.5*\\linewidth = 251.14pt; with the label font set to the caption size,
the symbols in the figure print at the same size as the caption text.  Change
PRINT_PT if the \\includegraphics width changes, and CAPTION_PT if the caption
font ever changes.

Output: nagumo-tangent-cones.pdf, beside this script.
"""
import os

import numpy as np
import matplotlib.pyplot as plt
from matplotlib.patches import Wedge, FancyArrow
from matplotlib.backends.backend_agg import FigureCanvasAgg

OUTDIR = os.path.dirname(os.path.abspath(__file__))

blues = ['#002447', '#003c76', '#0055A4', '#006CD4', '#0085ff', '#239cff', '#58b1ff']
oranges = ['#471b00', '#752d00', '#a43e00', '#d35000', '#ff6100', '#ff7f1a', '#ff9b56']
grays = ['#1a1a1a', '#333333', '#4d4d4d', '#666666', '#999999', '#cccccc', '#e6e6e6']

LINEWIDTH_PT = 502.27739     # \linewidth of the textbook target, main.tex
PRINT_PT = 0.50*LINEWIDTH_PT  # the \includegraphics width in nonlinearsystems.tex
CAPTION_PT = 10.95            # measured: captions print at \normalsize, not
                              # \small.  macros-packages sets font=small, but
                              # macros-textbook then issues font={color=...},
                              # which replaces rather than appends.  Use 10 here
                              # if that is ever changed to font+=.

plt.rcParams.update({
    "text.usetex": True,
    "font.family": "serif",
    "font.serif": ["Computer Modern Roman"],
    "text.latex.preamble": r"\usepackage{amsmath,amssymb,amsfonts}",
    "font.size": CAPTION_PT,
})

# ---------------------------------------------------------------- the set S
hgt = 0.0                          # the chord: S also requires x_2 >= hgt
xcorner = np.sqrt(1.0 - hgt**2)    # arc meets chord at (+-xcorner, hgt)

theta_x = np.deg2rad(130.0)        # the smooth boundary point, on the arc
psmooth = np.array([np.cos(theta_x), np.sin(theta_x)])
pcorner = np.array([xcorner, hgt])


def unit(angle_deg):
    a = np.deg2rad(angle_deg)
    return np.array([np.cos(a), np.sin(a)])


def proj(p):
    """Exact Euclidean projection of p onto S = disk \\cap half-plane.

    The minimizer of ||p-u|| over S lies in the relative interior of one of
    the two faces or at one of the two corners, so the projection is the best
    of four explicit candidates.
    """
    p = np.asarray(p, dtype=float)
    if np.linalg.norm(p) <= 1.0 and p[1] >= hgt:
        return p.copy()
    cands = []
    u = np.array([p[0], max(p[1], hgt)])           # onto the chord
    if np.linalg.norm(u) <= 1.0 + 1e-14:
        cands.append(u)
    nrm = np.linalg.norm(p)
    if nrm > 0:
        u = p/nrm                                  # onto the arc
        if u[1] >= hgt - 1e-14:
            cands.append(u)
    cands.append(np.array([xcorner, hgt]))         # the two corners
    cands.append(np.array([-xcorner, hgt]))
    return min(cands, key=lambda u: np.linalg.norm(p - u))


def dist(p):
    """Distance from p to S."""
    return float(np.linalg.norm(np.asarray(p, dtype=float) - proj(p)))


# --------------------------------------------- the two cones, as angle spans
# At the smooth point the only active constraint is the disk, whose outward
# normal is psmooth; the cone is the half-plane {z : psmooth.z <= 0}.
ang_nx = np.rad2deg(theta_x)
span_x = (ang_nx + 90.0, ang_nx + 270.0)
inward_x = ang_nx + 180.0          # the inward normal, the middle of the span

# At the corner both constraints are active, with outward normals pcorner and
# (0,-1); the cone is {z : pcorner.z <= 0} \cap {z : z_2 >= 0}, the wedge
# between the arc's tangent direction and the chord direction (-1,0).
ang_ny = np.rad2deg(np.arctan2(pcorner[1], pcorner[0]))
span_y = (ang_ny + 90.0, 180.0)

# ------------------------------------------------------- the six directions
ARROW = 0.38      # drawn length of every direction
CONE = 0.62       # drawn radius of every cone

dirs_x = [(inward_x - 28.0, 'in'),                # strictly inward
          (span_x[1], 'tan'),                     # tangent to the arc
          (inward_x + 180.0 + 22.0, 'out')]       # outward, inadmissible
dirs_y = [(0.5*(span_y[0] + span_y[1]), 'in'),    # strictly inward
          (span_y[1], 'tan'),                     # along the chord
          (0.5*span_y[0], 'out')]                 # out through the arc

# --------------------------------------------- plotting limits from the ink
arc = np.linspace(np.arctan2(hgt, xcorner), np.pi - np.arctan2(hgt, xcorner), 400)
bnd = np.column_stack([np.cos(arc), np.sin(arc)])
bnd = np.vstack([bnd, [-xcorner, hgt], [xcorner, hgt]])

ink = [bnd]
for centre, span, dirs in ((psmooth, span_x, dirs_x), (pcorner, span_y, dirs_y)):
    sweep = np.linspace(span[0], span[1], 200)
    ink.append(centre + CONE*np.column_stack([np.cos(np.deg2rad(sweep)),
                                              np.sin(np.deg2rad(sweep))]))
    ink.append(np.array([centre + ARROW*unit(a) for a, _ in dirs]))
ink = np.vstack(ink)
PAD = 0.04
xlo, xhi = ink[:, 0].min() - PAD, ink[:, 0].max() + PAD
ylo, yhi = ink[:, 1].min() - PAD, ink[:, 1].max() + PAD


# ------------------------------------------------------------------- figure
def build(figw):
    """Draw the whole figure at a given width in inches."""
    fig = plt.figure(figsize=(figw, figw*(yhi - ylo)/(xhi - xlo)))
    ax = fig.add_axes([0.0, 0.0, 1.0, 1.0])   # the axes fills the figure

    # the set S, filled first so that the cones shade over it
    ax.fill(bnd[:, 0], bnd[:, 1], facecolor=grays[6], edgecolor='none', zorder=1)

    # the cones, over the set: most of each cone lies inside S, the point here
    for centre, span in ((psmooth, span_x), (pcorner, span_y)):
        ax.add_patch(Wedge(centre, CONE, span[0], span[1], facecolor=blues[5],
                           edgecolor='none', alpha=0.42, zorder=2))
        for a in span:
            ax.plot([centre[0], centre[0] + CONE*unit(a)[0]],
                    [centre[1], centre[1] + CONE*unit(a)[1]],
                    color=blues[3], lw=0.8, ls=(0, (4, 2)), zorder=4)

    # the boundary of S, drawn last so that it stays crisp under the shading
    ax.plot(np.append(bnd[:, 0], bnd[0, 0]), np.append(bnd[:, 1], bnd[0, 1]),
            color=grays[1], lw=1.1, zorder=5)

    # the six directions
    for centre, dirs in ((psmooth, dirs_x), (pcorner, dirs_y)):
        for angle, kind in dirs:
            v = ARROW*unit(angle)
            col = oranges[3] if kind == 'out' else blues[1]
            ax.add_patch(FancyArrow(centre[0], centre[1], v[0], v[1],
                                    width=0.008, head_width=0.055,
                                    head_length=0.072, length_includes_head=True,
                                    color=col, zorder=6))

    for centre in (psmooth, pcorner):
        ax.plot(*centre, 'o', color=grays[0], ms=3.4, zorder=7)

    # the point labels, offset in typographic points so that they sit close to
    # their marks whatever the figure width
    ax.annotate(r'$x$', xy=psmooth, xytext=(-1.5, 3.5),
                textcoords='offset points', ha='center', va='bottom',
                color=grays[0], zorder=8)
    ax.annotate(r'$y$', xy=pcorner, xytext=(2.0, -3.5),
                textcoords='offset points', ha='center', va='top',
                color=grays[0], zorder=8)

    cone_x = psmooth + 0.52*unit(inward_x - 55.0)
    cone_y = pcorner + 0.56*unit(0.5*(span_y[0] + span_y[1]) + 20.0)
    ax.text(cone_x[0], cone_x[1], r'$\mathcal{C}_S(x)$', ha='center',
            va='center', color=blues[1], zorder=8)
    ax.text(cone_y[0], cone_y[1], r'$\mathcal{C}_S(y)$', ha='center',
            va='center', color=blues[1], zorder=8)
    ax.text(0.06, 0.17, r'$S$', ha='center', va='center', color=grays[0],
            zorder=8)

    ax.set_xlim(xlo, xhi)
    ax.set_ylim(ylo, yhi)
    ax.set_aspect('equal')
    ax.axis('off')
    return fig


def tight_width_in(fig):
    """Width in inches of what savefig(bbox_inches='tight', pad_inches=0) saves."""
    return fig.get_tightbbox(FigureCanvasAgg(fig).get_renderer()).width


# The ink scales with the figure width whereas the labels keep a fixed point
# size, so the width that saves to exactly PRINT_PT is found by iteration.
figw = PRINT_PT/72.0
for _ in range(6):
    fig = build(figw)
    figw *= (PRINT_PT/72.0)/tight_width_in(fig)
    plt.close(fig)

fig = build(figw)
saved_pt = 72.0*tight_width_in(fig)
assert abs(saved_pt - PRINT_PT) < 0.5, saved_pt
fig.savefig(os.path.join(OUTDIR, 'nagumo-tangent-cones.pdf'),
            bbox_inches='tight', pad_inches=0.0)
print('wrote nagumo-tangent-cones.pdf  (%.1fpt wide, printed at %.1fpt, '
      'aspect height/width = %.3f)'
      % (saved_pt, PRINT_PT, (yhi - ylo)/(xhi - xlo)))

# ------------------------------------------------------------------- checks
print()

# (i) the saved width is the printed width, so the symbols print at CAPTION_PT
assert abs(saved_pt/PRINT_PT - 1.0) < 2e-3
print('ok  the graphic is saved at its printed size, so the %.0fpt symbols '
      'print at %.0fpt, the caption size' % (CAPTION_PT, CAPTION_PT))

# (ii) S is convex and the projection is exact: compare against a fine search
rng = np.random.default_rng(0)
grid = np.linspace(-1.6, 1.6, 1201)
GX, GY = np.meshgrid(grid, grid)
feas = (GX**2 + GY**2 <= 1.0) & (GY >= hgt)
pts = np.column_stack([GX[feas], GY[feas]])
worst = 0.0
for _ in range(300):
    p = rng.uniform(-1.9, 1.9, 2)
    worst = max(worst, dist(p) - np.min(np.linalg.norm(pts - p, axis=1)))
assert worst < 2e-3, worst
print('ok  the closed-form projection matches a 1201x1201 brute-force '
      'search to %.1e' % worst)

for _ in range(2000):
    a_, b_ = pts[rng.integers(len(pts))], pts[rng.integers(len(pts))]
    t = rng.uniform()
    m = t*a_ + (1 - t)*b_
    assert np.linalg.norm(m) <= 1 + 1e-12 and m[1] >= hgt - 1e-12
print('ok  S is convex')

# (iii) the two marked points are on the boundary, one smooth and one a corner
assert abs(np.linalg.norm(psmooth) - 1.0) < 1e-12 and psmooth[1] > hgt
assert abs(np.linalg.norm(pcorner) - 1.0) < 1e-12 and abs(pcorner[1] - hgt) < 1e-12
print('ok  x lies on the arc only; y lies on the arc and on the chord')

# (iv) the drawn cones agree with the definition, tested through dist(.)/h
def in_cone_numerically(centre, z, tol=5e-3):
    """liminf_{h->0+} dist(centre+h z, S)/h == 0, tested on a shrinking h."""
    return all(dist(centre + h*z)/h < tol for h in (1e-3, 1e-4, 1e-5))


def in_cone_drawn(centre, angle, span):
    lo, hi = span
    return (angle - lo) % 360.0 <= (hi - lo) % 360.0 + 1e-9


for centre, span in ((psmooth, span_x), (pcorner, span_y)):
    for angle in np.arange(0.0, 360.0, 1.0):
        lo, hi = span
        # skip the two razor-thin margins where the numerical test is noisy
        if min(abs((angle - lo + 180) % 360 - 180),
               abs((angle - hi + 180) % 360 - 180)) < 1.5:
            continue
        assert in_cone_drawn(centre, angle, span) == \
            in_cone_numerically(centre, unit(angle)), (centre, angle)
print('ok  both drawn cones agree with the liminf definition at every '
      'direction, one degree apart')

# (v) the algebraic descriptions used to compute the two spans
for angle in np.arange(0.0, 360.0, 0.5):
    z = unit(angle)
    assert in_cone_drawn(psmooth, angle, span_x) == (psmooth @ z <= 1e-12)
    assert in_cone_drawn(pcorner, angle, span_y) == \
        ((pcorner @ z <= 1e-12) and (z[1] >= -1e-12))
print('ok  C_S(x) = {z : x.z <= 0} is a half-plane, and '
      'C_S(y) = {z : z_1 <= 0, z_2 >= 0} is a wedge of %.0f degrees'
      % ((span_y[1] - span_y[0]) % 360.0))

# (vi) the six drawn directions are labelled correctly
for centre, dirs, span in ((psmooth, dirs_x, span_x), (pcorner, dirs_y, span_y)):
    for angle, kind in dirs:
        insidecone = in_cone_drawn(centre, angle, span)
        onedge = min(abs((angle - span[0] + 180) % 360 - 180),
                     abs((angle - span[1] + 180) % 360 - 180)) < 1e-9
        assert (kind == 'out') != insidecone
        assert (kind == 'tan') == onedge
        if kind == 'in':
            assert not onedge and in_cone_numerically(centre, unit(angle))
print('ok  at each point: one strictly interior direction, one on the cone '
      'boundary, one outside the cone')

# (vii) the outward direction at the corner violates only the arc constraint
z = unit(dirs_y[2][0])
assert pcorner @ z > 0 and z[1] > 0
print('ok  the inadmissible direction at the corner satisfies the chord '
      'condition and fails the arc condition')

# (viii) a vector field taking these values would indeed leave S: the drawn
#        outward directions have a strictly positive escape rate
for centre, dirs in ((psmooth, dirs_x), (pcorner, dirs_y)):
    rate = dist(centre + 1e-4*unit(dirs[2][0]))/1e-4
    assert rate > 0.1, rate
print('ok  along each outward direction dist(x+hz,S)/h stays bounded away '
      'from zero')

print('\nall checks passed')
