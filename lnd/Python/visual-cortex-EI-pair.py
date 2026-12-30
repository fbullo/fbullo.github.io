# Python script of the textbook "Lectures on Neural Dynamics",
# by Francesco Bullo, https://fbullo.github.io/lnd

"""Parameters of the excitatory-inhibitory pair in the visual cortex of the mouse, estimated from public recordings.
Data: A. Sanzeni, B. Akitake, H. C. Goldbach, C. E. Leedy, N. Brunel, M. H. Histed, "Inhibition stabilization is a widespread
property of cortical networks", eLife 9:e54875, 2020.  Copy data.zip of
https://github.com/histedlab/code-Sanzeni-inhibition-stabilization-cortex into the folder DATA (license CC-BY 4.0).
Model: x = (xE, xI) are the average rates, and the light of intensity l excites the inhibitory neurons.  With deviations from the
equilibrium without light, dxE/dt = max(aEE dxE - aEI dxI, -xE/tauE) and dxI/dt = aIE dxE - aII dxI + b l.
Step 1: the slopes of the equilibria give aEE/aEI and aIE/aII.  Step 2: the time course gives aEI, aII, b l and tauE.
Output: visual-cortex-EI-pair.pdf, written beside this script, and the numbers quoted in the book on the terminal."""
import io, os, sys, zipfile
from concurrent.futures import ProcessPoolExecutor
import numpy as np
from scipy.optimize import least_squares

OUTDIR = os.path.dirname(os.path.abspath(__file__))
DATA = sys.argv[1] if len(sys.argv) > 1 else os.path.join(OUTDIR, "..", "Datasets", "VisualCortex-Sanzeni2020")
with zipfile.ZipFile(os.path.join(DATA, "data.zip")) as z:
    V, DE, DI = (np.load(io.BytesIO(z.read("data/" + f)), allow_pickle=False) for f in ("V1_data.npz", "dynamics_E.npz", "dynamics_I.npz"))
    inh, light = V["isInhibitory"] == 1, V["powers"]                  # intensity 1 = minimum of the inhibitory rate
    RE, RI = V["rates"][~inh], V["rates"][inh]                        # neurons x intensities, spikes/s
    YE, YI, t = DE["rate"], DI["rate"], 1000*(DE["t"] - 0.02)         # neurons x times, t in ms, light on at t = 0
LOW, HIGH = light < 0.85, (light > 1.35) & (light < 4.05)             # both populations active; excitatory population nearly silent
START, END, BEFORE, H = 1.5, 80., t < -2, 0.25                        # window of the fit, times before the light, step in ms
NE, NI = len(RE), len(RI)

def slopes(rE, rI):
    sE, sI, s0 = (np.polyfit(light[m], r[m], 1)[0] for m, r in ((LOW, rE), (LOW, rI), (HIGH, rI)))
    return sE, sI, s0

def simulate(p, x0, T):                                               # Heun's method
    aEE, aEI, aIE, aII, b, tauE = p; X = np.empty((int(round(T/H)) + 1, 2)); X[0] = E, I = E0, I0 = x0
    def f(E, I): return max(aEE*(E - E0) - aEI*(I - I0), -E/tauE), aIE*(E - E0) - aII*(I - I0) + b
    for k in range(1, len(X)):
        u, v = f(E, I); U, W = f(E + H*u, I + H*v); E, I = E + H*(u + U)/2, I + H*(v + W)/2
        if abs(E) + abs(I) > 1e3: X[k:] = 1e3; break
        X[k] = E, I
    return X

def fit(kE, kI, starts):                                              # kE, kI: the neurons in the averages
    sE, sI, s0 = slopes(RE[kE].mean(0), RI[kI].mean(0)); r1, r2 = sI/sE, (sI - s0)/sE
    yE, yI = YE[kE].mean(0), YI[kI].mean(0); x0 = yE[BEFORE].mean(), yI[BEFORE].mean()
    m = (t > START) & (t < END); j = np.round(t[m]/H).astype(int)
    def full(q): aEI, aII, b, tauE = np.exp(q); return r1*aEI, aEI, r2*aII, aII, b, tauE
    def residual(q):                                                  # last entry: penalty for an unstable equilibrium
        p = full(q); X = simulate(p, x0, END + 1)[j]
        return np.concatenate([X[:, 0] - yE[m], (X[:, 1] - yI[m])/np.sqrt(NE/NI), [50*max(0, p[0] - p[3] + 0.002)]])
    best = min((least_squares(residual, np.log(s), max_nfev=60, bounds=(np.log(1e-3), np.log(60))) for s in starts), key=lambda o: o.cost)
    p = full(best.x); return np.array([r1, r2, *p, 1 + p[0]*p[5], p[1]*p[5], sE, sI, s0]), x0

STARTS = [(.1, .24, 1.2, 9.), (.03, .1, 1., 10.), (.2, .5, 2., 6.), (.5, 1.2, 4., 8.)]
def resample(seed):
    g = np.random.default_rng(seed); return fit(g.integers(0, NE, NE), g.integers(0, NI, NI), STARTS[:3])[0]

if __name__ == "__main__":
    import matplotlib.pyplot as plt
    q, x0 = fit(slice(None), slice(None), STARTS)
    with ProcessPoolExecutor(min(8, os.cpu_count())) as pool: Q = np.array(list(pool.map(resample, range(400), chunksize=10)))
    lo, hi = np.percentile(Q, [2.5, 97.5], axis=0); print("%d excitatory and %d inhibitory neurons" % (NE, NI))
    for k, name in enumerate(["(wEE-1)/wEI", "wIE/(1+wII)", "aEE = (wEE-1)/tauE [1/ms]", "aEI = wEI/tauE [1/ms]", "aIE = wIE/tauI [1/ms]",
                              "aII = (1+wII)/tauI [1/ms]", "b l", "tauE [ms]", "wEE", "wEI", "slope E", "slope I", "slope I, E silent"]):
        print("%-28s %7.3f   95%% interval [%.3f, %.3f]" % (name, q[k], lo[k], hi[k]))
    A = np.array([[q[2], -q[3]], [q[4], -q[5]]]); print("eigenvalues of A [1/ms]:", np.linalg.eigvals(A)); print("smallest wEE:", Q[:, 8].min())
    print("resamples at the constraint on the trace: %.2f" % np.mean(Q[:, 2] - Q[:, 5] > -0.003))

    BLUE, ORANGE, GRAY = "#006CD4", "#d35000", "#4d4d4d"
    plt.rcParams.update({"text.usetex": True, "font.family": "serif", "font.serif": ["Computer Modern Roman"], "font.size": 10})
    fig, ax = plt.subplots(1, 2, figsize=(6.6, 2.35))
    for R, c, s in ((RE, ORANGE, q[10]), (RI, BLUE, q[11])):
        y, e = R.mean(0), R.std(0, ddof=1)/np.sqrt(len(R)); ax[0].fill_between(light, y - e, y + e, color=c, alpha=0.2, linewidth=0); ax[0].plot(light, y, color=c)
        l = light[LOW]; ax[0].plot(l, y[LOW].mean() + s*(l - l.mean()), "k--", linewidth=1)
    l = light[HIGH]; ax[0].plot(l, RI.mean(0)[HIGH].mean() + q[12]*(l - l.mean()), "k--", linewidth=1)
    ax[0].set_xlabel(r"light intensity $\ell$"); ax[0].set_ylabel("rate (spikes/s)"); ax[0].set_title("(a) stationary responses", fontsize=10); ax[0].set_xlim(0, 4.9)
    ax[0].text(3.9, 7.5, "inhibitory", color=BLUE, ha="right"); ax[0].text(3.9, 1.5, "excitatory", color=ORANGE, ha="right")
    T = np.arange(0, END + H/2, H); X = simulate(q[2:8], x0, END)
    for Y, c, k in ((YE, ORANGE, 0), (YI, BLUE, 1)):
        m = (np.abs(t) > 0.6) & (t > -25) & (t < END); ax[1].plot(t[m], Y.mean(0)[m], color=c, linewidth=0.7, alpha=0.75)
        ax[1].plot(np.r_[-25, T], np.r_[x0[k], X[:, k]], "k--", linewidth=1.2)
    ax[1].axvline(0, color=GRAY, linewidth=0.7); ax[1].set_xlim(-25, END); ax[1].set_xlabel("time after the onset of the light (ms)"); ax[1].set_title("(b) time course", fontsize=10)
    for a in ax:
        a.set_ylim(0, 14.5)
        for s in ("top", "right"): a.spines[s].set_visible(False)
    fig.tight_layout(pad=0.6, w_pad=1.5); fig.savefig(os.path.join(OUTDIR, "visual-cortex-EI-pair.pdf"))
