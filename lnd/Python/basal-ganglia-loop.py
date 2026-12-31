# Python script of the textbook "Lectures on Neural Dynamics",
# by Francesco Bullo, https://fbullo.github.io/lnd

"""The loop between the subthalamic nucleus (STN) and the globus pallidus (GPe), with the model and the parameters of
A. J. Nevado Holgado, J. R. Terry, and R. Bogacz, Journal of Neuroscience 30(37):12340-12352, 2010 (Equations (2)-(4), Tables 1 and 3).
Left: firing rate of the STN without delays. Right: firing rate of the STN with the transmission delays of the article.
Output: basal-ganglia-loop.pdf, written beside this script."""
import os
import numpy as np
import matplotlib.pyplot as plt

plt.rcParams.update({"text.usetex": True, "font.family": "serif", "font.serif": ["Computer Modern Roman"],
                     "text.latex.preamble": r"\usepackage{amsmath,amssymb,amsfonts}",
                     "font.size": 10, "axes.labelsize": 10, "xtick.labelsize": 9, "ytick.labelsize": 9})
BLUE, ORANGE, GRAY = "#006CD4", "#d35000", "#4d4d4d"
OUTDIR = os.path.dirname(os.path.abspath(__file__))

tauS, tauG = 6.0, 14.0                                  # time constants [ms]
MS, BS, MG, BG = 300.0, 17.0, 400.0, 75.0               # maximum rate and rate without input [spikes/s]
CTX, STR = 27.0, 2.0                                    # rates of the cortex and of the striatum [spikes/s]
DELAYS = dict(SG=6.0, GS=6.0, GG=4.0)                   # transmission delays [ms]
#                  wSG   wGS   wGG   wCS   wXG
WEIGHTS = {"healthy": (19.0, 1.12, 6.60, 2.42, 15.1), "Parkinson's disease": (20.0, 10.7, 12.3, 9.2, 139.4)}
phi = lambda y, M, B: M/(1 + (M - B)/B*np.exp(-4*y/M))   # sigmoid with values in (0, M), phi(0) = B, maximum slope 1

def simulate(weights, scale, x0, T=400.0, h=0.02):
    """Heun method; the delays are multiplied by scale, and the initial history is constant."""
    wSG, wGS, wGG, wCS, wXG = weights
    dSG, dGS, dGG = (int(round(scale*DELAYS[k]/h)) for k in ("SG", "GS", "GG"))
    m, n = max(dSG, dGS, dGG), int(T/h)
    S, G = np.full(n + m + 1, float(x0[0])), np.full(n + m + 1, float(x0[1]))
    f = lambda s, g, sSG, gGS, gGG: ((-s + phi(-wGS*gGS + wCS*CTX, MS, BS))/tauS, (-g + phi(wSG*sSG - wGG*gGG - wXG*STR, MG, BG))/tauG)
    for k in range(m, n + m):
        a = f(S[k], G[k], S[k-dSG], G[k-dGS], G[k-dGG])
        s1, g1 = S[k] + h*a[0], G[k] + h*a[1]
        S[k+1], G[k+1] = s1, g1                          # predictor, used when a delay is zero
        b = f(s1, g1, S[k+1-dSG], G[k+1-dGS], G[k+1-dGG])
        S[k+1], G[k+1] = S[k] + h/2*(a[0] + b[0]), G[k] + h/2*(a[1] + b[1])
    return h*np.arange(n + 1), S[m:], G[m:]

def critical_scale(weights):
    """Smallest common factor of the delays for which the linearization at the equilibrium is not exponentially stable.
    The eigenvalues of the delay equation are computed by Chebyshev collocation."""
    from scipy.optimize import brentq
    wSG, wGS, wGG, wCS, wXG = weights
    G = lambda S: brentq(lambda g: phi(wSG*S - wGG*g - wXG*STR, MG, BG) - g, 0, MG)
    S = brentq(lambda s: phi(-wGS*G(s) + wCS*CTX, MS, BS) - s, 0, MS)
    slopeS, slopeG = 4*S*(1 - S/MS)/MS, 4*G(S)*(1 - G(S)/MG)/MG
    N = 40; x = np.cos(np.pi*np.arange(N + 1)/N); c = np.r_[2, np.ones(N - 1), 2]*(-1.0)**np.arange(N + 1)
    X = np.tile(x, (N + 1, 1)).T; D = np.outer(c, 1/c)/(X - X.T + np.eye(N + 1)); D -= np.diag(D.sum(1))
    def row(y):                                          # values at y of the interpolating polynomial
        w = np.r_[0.5, np.ones(N - 1), 0.5]*(-1.0)**np.arange(N + 1); d = y - x
        return (np.abs(d) < 1e-14).astype(float) if np.any(np.abs(d) < 1e-14) else (w/d)/(w/d).sum()
    def abscissa(s):
        h = s*max(DELAYS.values()); A = np.kron(2*D/h, np.eye(2)); A[:2] = 0; A[:2, :2] = np.diag([-1/tauS, -1/tauG])
        A[0, 1::2] -= slopeS*wGS/tauS*row(1 - 2*s*DELAYS["GS"]/h); A[1, 0::2] += slopeG*wSG/tauG*row(1 - 2*s*DELAYS["SG"]/h)
        A[1, 1::2] -= slopeG*wGG/tauG*row(1 - 2*s*DELAYS["GG"]/h); return np.linalg.eigvals(A).real.max()
    grid = np.linspace(0.05, 3, 60); v = [abscissa(s) for s in grid]; i = np.flatnonzero(np.diff(np.sign(v)))[0]
    return brentq(abscissa, grid[i], grid[i + 1])

for name, w in WEIGHTS.items(): print(name, "| critical factor of the delays %.3f" % critical_scale(w))
fig, axes = plt.subplots(1, 2, figsize=(6.3, 2.3), sharey=True)
for ax, scale, title in zip(axes, (0.0, 1.0), ("without delays", "with transmission delays")):
    for (name, w), color in zip(WEIGHTS.items(), (BLUE, ORANGE)):
        t, S, G = simulate(w, scale, (100.0, 20.0))
        ax.plot(t, S, color=color, linewidth=1.3, label=name)
        z = np.flatnonzero((S[:-1] < S[-7500:].mean()) & (S[1:] >= S[-7500:].mean())); late = S[-5000:]
        print(title, "|", name, "| final STN %.2f GPe %.2f" % (S[-1], G[-1]), "| range in the last 100 ms %.3f" % np.ptp(late), "min %.1f max %.1f" % (late.min(), late.max()), "| frequency %.1f Hz" % (1000/np.diff(t[z])[-3:].mean()) if np.ptp(late) > 1 else "")
    ax.set_title(title, fontsize=10); ax.set_xlim(0, 300); ax.set_ylim(0, 105); ax.set_xlabel(r"time [ms]")
    for q in ("top", "right"): ax.spines[q].set_visible(False)
axes[0].set_ylabel(r"$x_{\textup{E}}(t)$ [spikes/s]"); axes[0].legend(frameon=False, fontsize=9, loc="upper right")
fig.tight_layout(pad=0.3, w_pad=1.2)
fig.savefig(os.path.join(OUTDIR, "basal-ganglia-loop.pdf"))
