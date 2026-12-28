# Python script of the textbook "Lectures on Neural Dynamics",
# by Francesco Bullo, https://fbullo.github.io/lnd

"""Left: a strongly convex and smooth function between its lower and upper quadratic bounds at a point.
Right: the absolute value and its Moreau envelopes (Huber functions) for two values of gamma.
Output: convexity-moreau.pdf, written beside this script."""
import os
import numpy as np
import matplotlib.pyplot as plt

plt.rcParams.update({"text.usetex": True, "font.family": "serif", "font.serif": ["Computer Modern Roman"],
                     "text.latex.preamble": r"\usepackage{amsmath,amssymb,amsfonts}",
                     "font.size": 10, "axes.labelsize": 10, "xtick.labelsize": 9, "ytick.labelsize": 9})
BLUE, LIGHTBLUE, ORANGE, GRAY = "#006CD4", "#58b1ff", "#d35000", "#4d4d4d"
OUTDIR = os.path.dirname(os.path.abspath(__file__))

# f(x) = x^2/4 + log(1+exp(2x)) - x has second derivative 1/2 + 4 s(1-s), s = logistic(2x), in [1/2, 3/2]
MU, L, X0 = 0.5, 1.5, 1.1
f = lambda x: x**2/4 + np.logaddexp(0, 2*x) - x
df = lambda x: x/2 + 2/(1 + np.exp(-2*x)) - 1
q = lambda x, c: f(X0) + df(X0)*(x - X0) + c/2*(x - X0)**2
x = np.linspace(-3, 4, 701)
assert np.all(q(x, MU) <= f(x) + 1e-12) and np.all(f(x) <= q(x, L) + 1e-12)

fig, (a0, a1) = plt.subplots(1, 2, figsize=(6.3, 2.35))
a0.plot(x, q(x, L), color=ORANGE, linewidth=1.3, linestyle="--")
a0.plot(x, f(x), color=BLUE, linewidth=1.8)
a0.plot(x, q(x, MU), color=GRAY, linewidth=1.3, linestyle="-.")
a0.plot(x, q(x, 0), color=GRAY, linewidth=0.8)
a0.plot(X0, f(X0), "o", color="black", markersize=4.5, zorder=5)
a0.set_xlim(-3, 4); a0.set_ylim(-1.6, 5.4)
a0.text(-1.32, 4.75, r"$L$-smooth bound", color="#cc4d00", ha="left", va="center")
a0.text(-2.92, 2.95, r"$f(y)$", color=BLUE, ha="left", va="center")
a0.text(-2.92, 0.95, r"$\mu$-convex", color=GRAY, ha="left", va="center")
a0.text(-2.92, 0.35, r"bound", color=GRAY, ha="left", va="center")
a0.text(-0.45, -1.0, r"tangent line", color=GRAY, ha="left", va="center")
a0.set_xticks([X0]); a0.set_xticklabels([r"$x$"]); a0.set_yticks([]); a0.set_xlabel(r"$y$", labelpad=-9, x=0.98)

z = np.linspace(-3, 3, 601)
env = lambda v, g: np.where(np.abs(v) <= g, v**2/(2*g), np.abs(v) - g/2)
a1.plot(z, np.abs(z), color=GRAY, linewidth=1.3)
a1.plot(z, env(z, 0.5), color=BLUE, linewidth=1.8)
a1.plot(z, env(z, 2.0), color=ORANGE, linewidth=1.8, linestyle="--")
a1.set_xlim(-3, 3); a1.set_ylim(-0.12, 3.1); a1.set_xticks([-2, 0, 2]); a1.set_yticks([0, 1, 2, 3]); a1.set_xlabel(r"$x$", labelpad=1)
a1.text(-1.95, 2.72, r"$|x|$", color=GRAY, ha="left", va="center")
a1.text(0.0, 1.25, r"$\gamma=\frac{1}{2}$", color=BLUE, ha="center", va="center")
a1.text(2.35, 0.72, r"$\gamma=2$", color="#cc4d00", ha="center", va="center")
for ax in (a0, a1):
    for sp in ("top", "right"): ax.spines[sp].set_visible(False)
fig.tight_layout(pad=0.3, w_pad=2.0)
fig.savefig(os.path.join(OUTDIR, "convexity-moreau.pdf"))
