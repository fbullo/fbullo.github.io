# Python script of the textbook "Lectures on Neural Dynamics",
# by Francesco Bullo, https://fbullo.github.io/lnd

"""Effective coupling matrix of ten classes of neurons of C. elegans, estimated from public recordings.
Data: F. Randi, A. K. Sharma, S. Dvali, A. M. Leifer, "Neural signal propagation atlas of Caenorhabditis elegans",
Nature 623:406-414, 2023.  Copy the folder raw_extracted_data of https://osf.io/e2syt and the three tables aconnectome_white_1986_whole.csv,
aconnectome_witvliet_2020_7.csv, aconnectome_witvliet_2020_8.csv of https://github.com/francescorandi/wormneuroatlas (folder
wormneuroatlas/data) into DATA/raw_extracted_data and DATA/wiring.
Model: x(k+1) = A x(k) + noise in time bins of 2 s, w_ij = a_ij/(1 - a_ii) for i different from j, w_ii = 0.
The response of i to j over all paths of the network is the entry (i,j) of the inverse of I - W.
Output: effective-coupling-celegans.pdf, written beside this script, and the numbers quoted in the book on the terminal."""
import os, sys
from concurrent.futures import ThreadPoolExecutor
import numpy as np
import pandas as pd
import matplotlib.pyplot as plt

OUTDIR = os.path.dirname(os.path.abspath(__file__))
DATA = sys.argv[1] if len(sys.argv) > 1 else os.path.join(OUTDIR, "..", "Datasets", "Celegans-Randi2023")
CACHE = os.path.join(DATA, "processed", "ten-classes-2s.npz")
S = "RMDV AVE AVJ AWB RME RMDD AVD URX FLP OLL".split()               # left and right neurons are averaged
n, REC, FRAMES, RIDGE = len(S), 113, 4, 0.1                           # 4 frames of 0.5 s per bin

def recording(k):
    f = os.path.join(DATA, "raw_extracted_data", "%d_" % k)
    L = [s.strip() for s in open(f + "labels.txt", encoding="utf-8", errors="replace").read().split("\n")]
    cols = {L.index(c + s): a for a, c in enumerate(S) for s in "LR" if L.count(c + s) == 1}
    stim = np.atleast_1d(np.loadtxt(f + "stim_neurons.txt")).astype(int); when = np.atleast_1d(np.loadtxt(f + "stim_volume_i.txt")).astype(int)
    T = len(np.atleast_1d(np.loadtxt(f + "t.txt"))); m = T//FRAMES; Z = np.full((m, n), np.nan); traces = {a: [] for a in range(n)}
    if cols:
        D = pd.read_csv(f + "gcamp.txt", sep=r"\s+", header=None, usecols=sorted(cols), dtype=float)
    for j, a in cols.items():
        x = D[j].to_numpy(); g = np.isfinite(x) & (x > 0)
        if g.sum() < 400: continue
        t = np.arange(T)/T; p = np.polyfit(t[g], np.log(x[g]), 2)       # photobleaching: log-quadratic baseline
        y = np.where(g, x/np.exp(np.polyval(p, t)), np.nan)[:m*FRAMES].reshape(m, FRAMES); c = np.isfinite(y).sum(1)
        y = np.where(c >= 2, np.nansum(y, 1)/np.maximum(c, 1), np.nan); traces[a].append((y - np.nanmean(y))/np.nanstd(y))
    for a, Y in traces.items():
        if Y: c = np.isfinite(Y).sum(0); Z[:, a] = np.where(c > 0, np.nansum(Y, 0)/np.maximum(c, 1), np.nan)
    return Z, np.array([(cols[s], v//FRAMES) for s, v in zip(stim, when) if s in cols]).reshape(-1, 2).astype(int)

def load():
    if not os.path.exists(CACHE):
        with ThreadPoolExecutor(6) as p: R = list(p.map(recording, range(REC)))
        os.makedirs(os.path.dirname(CACHE), exist_ok=True)
        np.savez_compressed(CACHE, **{"Z%d" % k: r[0] for k, r in enumerate(R)}, **{"E%d" % k: r[1] for k, r in enumerate(R)})
    d = np.load(CACHE); return [(d["Z%d" % k], d["E%d" % k]) for k in range(REC)]

def moments(Z, ev, lag):                                              # sums and counts of x(k+lag) x(k)', without the stimulations
    keep = np.ones(len(Z) - lag, bool)
    for _, v in ev: keep[max(v - lag, 0):v + 10] = False
    g = np.isfinite(Z); z = np.where(g, Z, 0); a, b, ga, gb = z[:-lag][keep], z[lag:][keep], g[:-lag][keep]*1., g[lag:][keep]*1.
    return np.array([a.T @ a, ga.T @ ga, b.T @ a, gb.T @ ga, np.diag((b**2).sum(0)), np.diag(gb.sum(0))])

def responses(Z, ev):                                                 # sums and counts of the change after the stimulation of j
    s = np.zeros((2, n, n))
    for j, v in ev:
        if v < 4 or v + 9 > len(Z): continue
        y, b = Z[v + 1:v + 8], Z[v - 4:v]; cy, cb = np.isfinite(y).sum(0), np.isfinite(b).sum(0); g = (cy > 3) & (cb > 1)
        q = np.nansum(y, 0)/np.maximum(cy, 1) - np.nansum(b, 0)/np.maximum(cb, 1); s[0, g, j] += q[g]; s[1, g, j] += 1
    return s

data = load(); off = ~np.eye(n, dtype=bool)
M1, M5, M10 = (np.array([moments(Z, e, lag) for Z, e in data]) for lag in (1, 5, 10)); Q = np.array([responses(Z, e) for Z, e in data])
def fit(R):
    s = M1[R].sum(0); C0, C1 = s[0]/s[1], s[2]/s[3]; e, V = np.linalg.eigh(C0); C0 = V @ np.diag(np.maximum(e, 0.02)) @ V.T
    A = np.array([np.linalg.solve(C0 + RIDGE*np.diag(np.arange(n) != i), C1[i]) for i in range(n)])
    W = A/(1 - np.diag(A))[:, None]; np.fill_diagonal(W, 0); return A, W, C0, np.diag(np.diag(C1)/np.diag(C0))
def response(R): s = Q[R].sum(0); return np.where(s[1] >= 3, s[0]/np.maximum(s[1], 1), np.nan)
def corr(a, b, mask=off): g = mask & np.isfinite(a) & np.isfinite(b); return np.corrcoef(a[g], b[g])[0, 1]
def r2(A, M, R, lag):
    s = M[R].sum(0); B = np.linalg.matrix_power(A, lag); v = np.diag(s[4])/np.diag(s[5])
    return np.mean(1 - (v - 2*np.diag(B @ (s[2]/s[3]).T) + np.diag(B @ (s[0]/s[1]) @ B.T))/v)

rng = np.random.default_rng(1); up = np.triu(off); rows, splits = [], []
for _ in range(200):
    p = rng.permutation(REC); a, b = p[:REC//2], p[REC//2:]
    (A, W, C, O), (_, V, _, _), F, G = fit(a), fit(b), response(a), response(b); splits.append((W, V, G))
    rows.append([corr(W, V), corr(W, G), corr(C, G), corr(F, G), corr(W - W.T, G - G.T, up), corr(F - F.T, G - G.T, up)]
                + [corr(np.linalg.inv(np.eye(n) - W), G)] + [f(X, M, b, lag) for M, lag in ((M1, 1), (M5, 5), (M10, 10)) for f, X in ((r2, O), (r2, A))])
rows = np.array(rows); names = ["W, half against half", "W predicts the responses", "correlation matrix predicts the responses", "responses, half against half",
         "antisymmetric part: W predicts the responses", "antisymmetric part: responses, half against half",
         "all paths: inverse of I - W predicts the responses", "R2 2 s own past", "R2 2 s W", "R2 10 s own past", "R2 10 s W", "R2 20 s own past", "R2 20 s W"]
for name, v, s in zip(names, rows.mean(0), rows.std(0)): print("%-52s %.3f  (sd over splits %.3f)" % (name, v, s))
A, W, C, _ = fit(np.arange(REC)); Wh = (W + W.T)/2
print("norm %.2f  symmetric share %.3f  tau (s) %.1f to %.1f  largest eigenvalue of the symmetric part %.2f" % (np.linalg.norm(W, 2), (Wh**2).sum()/(W**2).sum(), (2/(1 - np.diag(A))).min(), (2/(1 - np.diag(A))).max(), np.linalg.eigvalsh(Wh)[-1]))
# stability of tau_i dx_i/dt = -x_i + sum_j w_ij x_j (Chapter 2, "The worm C. elegans"): margins with P = I and P = diag(tau)
sym = lambda X: np.linalg.eigvalsh((X + X.T)/2)[-1]; tau = 2/(1 - np.diag(A)); B = np.sqrt(tau)
print("stability: margin 1 - lambda_max(sym W) = %.3f  spectral radius of |W| = %.3f  rate for P = diag(tau): %.4f 1/s, 1/(2 max tau) = %.4f 1/s"
      % (1 - sym(W), np.abs(np.linalg.eigvals(np.abs(W))).max(), -sym((W - np.eye(n))/np.outer(B, B)), 0.5/tau.max()))
half = np.array([[1 - sym(X), np.abs(np.linalg.eigvals(np.abs(X))).max(), np.linalg.norm(X - Y, 2)] for X, Y, _ in splits])
print("stability, 200 halves: margin %.3f to %.3f, spectral radius of |W| %.3f to %.3f, norm of the difference between two halves %.3f to %.3f" % (*half[:, 0].take([half[:, 0].argmin(), half[:, 0].argmax()]), half[:, 1].min(), half[:, 1].max(), half[:, 2].min(), half[:, 2].max()))
print("stimulations of the ten classes:", int(sum(len(e) for _, e in data)), " recordings with at least two classes:", sum(np.isfinite(Z).any(0).sum() > 1 for Z, _ in data))

wire = {t: np.zeros((n, n), bool) for t in ("electrical", "chemical")}   # wire[i, j]: a synapse from j to i in at least one table
for f in ("white_1986_whole", "witvliet_2020_7", "witvliet_2020_8"):
    for r in pd.read_csv(os.path.join(DATA, "wiring", "aconnectome_%s.csv" % f), sep="\t").itertuples():
        i, j = (S.index(c[:-1]) if c[-1:] in "LR" and c[:-1] in S else -1 for c in (r.post, r.pre))
        if i >= 0 and j >= 0 and i != j:
            wire[r.type][i, j] = True
            if r.type == "electrical": wire[r.type][j, i] = True
def auc(score, y): p, q = score[off & y], score[off & ~y]; return ((p[:, None] > q).mean() + 0.5*(p[:, None] == q).mean())
for name, y in (("any synapse", wire["electrical"] | wire["chemical"]), ("electrical", wire["electrical"]), ("chemical", wire["chemical"])):
    null = [auc(np.abs(W)[np.ix_(q, q)], y) for q in (rng.permutation(n) for _ in range(5000))]
    print("AUC %-12s %.2f (p = %.3f), correlation matrix %.2f, pairs %d" % (name, auc(np.abs(W), y), np.mean(np.array(null) >= auc(np.abs(W), y)), auc(np.abs(C), y), (off & y).sum()))

plt.rcParams.update({"text.usetex": True, "font.family": "serif", "font.serif": ["Computer Modern Roman"],
                     "text.latex.preamble": r"\usepackage{amsmath,amssymb,amsfonts}",
                     "font.size": 10, "axes.labelsize": 10, "xtick.labelsize": 9, "ytick.labelsize": 9})
from matplotlib.colors import LinearSegmentedColormap
BLUE, ORANGE, GRAY = "#006CD4", "#d35000", "#4d4d4d"; cmap = LinearSegmentedColormap.from_list("bo", [BLUE, "white", ORANGE])
k = int(np.argmin(np.abs(rows[:, :2] - rows[:, :2].mean(0)).sum(1))); W1, W2, G = splits[k]; print("split shown:", np.round(rows[k, :2], 2))
fig, ax = plt.subplots(1, 3, figsize=(6.6, 2.35), gridspec_kw={"width_ratios": [1.25, 1, 1]})
v = np.abs(W).max(); im = ax[0].imshow(W, cmap=cmap, vmin=-v, vmax=v); y, x = np.nonzero(off & (wire["electrical"] | wire["chemical"])); ax[0].plot(x, y, ".", color="black", markersize=2.5)
ax[0].set_xticks(range(n), S, rotation=90, fontsize=7); ax[0].set_yticks(range(n), S, fontsize=7); ax[0].tick_params(length=2)
ax[0].set_xlabel("sending neuron $j$", labelpad=1); ax[0].set_ylabel("receiving neuron $i$", labelpad=1)
cb = fig.colorbar(im, ax=ax[0], fraction=0.045, pad=0.03, ticks=[-0.2, 0, 0.2]); cb.ax.tick_params(labelsize=8, length=2); ax[0].set_title(r"(a) estimate $\widehat{W}$", fontsize=9.5)
for a, Y, t, l in ((ax[1], W2, "(b) reproducibility", r"$\widehat{w}_{ij}$, second half"), (ax[2], G, "(c) stimulation", "response of $i$ to $j$, second half")):
    for s, c in ((W1 >= 0, ORANGE), (W1 < 0, BLUE)): a.plot(W1[off & s], Y[off & s], ".", color=c, markersize=4)
    a.axhline(0, color=GRAY, linewidth=0.5); a.axvline(0, color=GRAY, linewidth=0.5); a.set_title(t, fontsize=9.5)
    a.set_xlabel(r"$\widehat{w}_{ij}$, first half", labelpad=1); a.set_ylabel(l, labelpad=1)
    for sp in ("top", "right"): a.spines[sp].set_visible(False)
fig.tight_layout(pad=0.3, w_pad=0.8); fig.savefig(os.path.join(OUTDIR, "effective-coupling-celegans.pdf"))
