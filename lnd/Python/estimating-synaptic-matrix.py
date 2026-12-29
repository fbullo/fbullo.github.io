# Python script of the textbook "Lectures on Neural Dynamics",
# by Francesco Bullo, https://fbullo.github.io/lnd

"""Estimate of the synaptic matrix W of a firing-rate network from its activity, in four experiments.
The network is xdot = -x + tanh(W x + u) with n = 20 neurons.  The activity is sampled every 0.02 time constants with
measurement noise, and W is the ridge estimate of the regression  atanh(x + xdot) - u = W x.
Output: estimating-synaptic-matrix.pdf, written beside this script, and the medians over 12 networks on the terminal."""
import os
import numpy as np
import matplotlib.pyplot as plt

plt.rcParams.update({"text.usetex": True, "font.family": "serif", "font.serif": ["Computer Modern Roman"],
                     "text.latex.preamble": r"\usepackage{amsmath,amssymb,amsfonts}",
                     "font.size": 10, "axes.labelsize": 10, "xtick.labelsize": 9, "ytick.labelsize": 9})
BLUE, ORANGE, GRAY = "#006CD4", "#d35000", "#4d4d4d"
OUTDIR = os.path.dirname(os.path.abspath(__file__))
N, DT, K, NOISE, AVG, RIDGE = 20, 0.02, 20000, 0.003, 5, 1e-4       # K samples: 400 time constants

def network(rng):                                                     # sparse W, symmetric part with largest eigenvalue 0.8
    A = rng.normal(size=(N, N))*(rng.random((N, N)) < 0.5)
    return A*0.8/np.linalg.eigvalsh((A + A.T)/2)[-1]

def activity(W, rng, kind):                                           # returns the samples of x and the measured input
    x, u, s = np.zeros(N), np.zeros(N), 0.0
    c, b = 0.5*rng.normal(size=N), rng.normal(size=N)
    X, U = np.empty((K, N)), np.empty((K, N))
    for k in range(K):
        if kind == "constant": u = c
        else: u = u - DT*u + np.sqrt(2*DT)*(0.15 if kind == "common" else 0.5)*rng.normal(size=N)
        s = s - DT*s + np.sqrt(2*DT)*rng.normal()
        X[k], U[k] = x, u
        x = x + DT*(-x + np.tanh(W @ x + u + (b*s if kind == "common" else 0)))
    return X, U

def estimate(X, U, rng):
    Y = X + NOISE*rng.normal(size=X.shape); w = np.ones(AVG)/AVG
    Y = np.apply_along_axis(lambda c: np.convolve(c, w, "valid"), 0, Y); U = U[AVG//2:len(U) - AVG//2]
    d = (Y[1:] - Y[:-1])/DT; Z = Y[:-1]
    T = np.arctanh(np.clip(Z + d, -0.999, 0.999)) - U[:-1]
    return np.linalg.solve(Z.T @ Z/len(Z) + RIDGE*np.eye(Z.shape[1]), Z.T @ T/len(Z)).T

kinds = [("rich", r"(a) rich inputs"), ("half", r"(b) 10 neurons recorded"),
         ("constant", r"(c) constant inputs"), ("common", r"(d) unmeasured input")]
fig, axes = plt.subplots(1, 4, figsize=(6.3, 1.95), sharex=True, sharey=True)
R = {k: [] for k, _ in kinds}
for seed in range(12):
    for (kind, title), ax in zip(kinds, axes):
        rng = np.random.default_rng(100 + seed); W = network(rng)
        X, U = activity(W, rng, kind); q = N//2 if kind == "half" else N
        X, U, V = X[:, :q], U[:, :q], W[:q, :q]
        E = estimate(X, U, rng); a, b = estimate(X[:K//2], U[:K//2], rng), estimate(X[K//2:], U[K//2:], rng)
        r = lambda p, s: np.corrcoef(p.ravel(), s.ravel())[0, 1]
        R[kind].append((np.linalg.norm(E - V)/np.linalg.norm(V), r(E, V), r(a, b)))
        if seed == 0:
            ax.plot([-2, 2], [-2, 2], color=GRAY, linewidth=0.7, linestyle=":")
            for s, c in ((V == 0, GRAY), (V > 0, ORANGE), (V < 0, BLUE)): ax.plot(V[s], E[s], ".", color=c, markersize=3)
            ax.set_title(title, fontsize=9.5); ax.set_xlabel(r"$w_{ij}$", labelpad=1)
            print(kind, "outside the axes:", int((np.abs(E) > 1).sum()), "of", E.size, "| largest", np.abs(E).max().round(2), "| this network", np.round(R[kind][0], 2))
axes[0].set_xlim(-1, 1); axes[0].set_ylim(-1, 1); axes[0].set_xticks([-1, 0, 1]); axes[0].set_yticks([-1, 0, 1])
axes[0].set_ylabel(r"estimate $\widehat{w}_{ij}$", labelpad=0)
for ax in axes:
    for sp in ("top", "right"): ax.spines[sp].set_visible(False)
fig.tight_layout(pad=0.3, w_pad=0.9)
fig.savefig(os.path.join(OUTDIR, "estimating-synaptic-matrix.pdf"))
for k, _ in kinds: print("%-9s relative error %.2f   correlation with W %.2f   correlation between the two halves %.2f" % (k, *np.median(R[k], axis=0)))
