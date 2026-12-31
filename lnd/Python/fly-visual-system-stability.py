# Python script of the textbook "Lectures on Neural Dynamics",
# by Francesco Bullo, https://fbullo.github.io/lnd

"""Excitation and inhibition in the 50 trained models of the visual system of the fly by
J. K. Lappalainen et al., Nature 634:1132-1140, 2024.  The model is tau_i dv_i/dt = -v_i + sum_j w_ij relu(v_j) + b_i + u_i.
For each model the script computes (1) the spectral radius of the matrix W restricted to the excitatory neurons,
(2) the equilibrium for a uniform gray image, (3) the largest real part of the eigenvalues of the
linearization at the equilibrium, (4) the spectral radius of W restricted to the active excitatory neurons, and (5) the largest
absolute value of the state after 2.55 s, for the solutions from the resting potentials and from a random initial condition.
Data: Datasets/FlyVision-Lappalainen2024 (see Datasets/README.md).  The results are stored in processed/stability.csv in the
same folder; the script computes this file again (about 5 minutes on 10 cores) if it is absent.
Output: fly-visual-system-stability.pdf, written beside this script."""
import io, json, os, zipfile
import multiprocessing
import numpy as np
import scipy.sparse as sp
import scipy.sparse.linalg as sla
import matplotlib.pyplot as plt
from matplotlib.path import Path
from scipy.spatial import ConvexHull

OUTDIR = os.path.dirname(os.path.abspath(__file__))
DATA = os.path.join(OUTDIR, "..", "Datasets", "FlyVision-Lappalainen2024")
RESULTS = os.path.join(DATA, "processed", "stability.csv")
RADIUS, GRAY = 15, 0.5                                  # columns (u,v) with |u|,|v|,|u+v| <= 15; intensity of the image
HEADER = "model,radius_excitatory,equilibrium_residual,active_fraction,abscissa,radius_active_excitatory,abscissa_check,largest_state_rest,largest_state_random"

def fill_hull(offsets):
    """The authors assume one synapse at each offset without data in the convex hull of the measured offsets."""
    known = np.array([o[0] for o in offsets])
    hull = Path(known[ConvexHull((1 + 1e-6)*known, False, "QJ").vertices])
    grid = np.concatenate(np.dstack(np.mgrid[known[:, 0].min():known[:, 0].max() + 1, known[:, 1].min():known[:, 1].max() + 1]))
    seen = set(map(tuple, known))
    return offsets + [[[u, v], 1] for u, v in grid[hull.contains_points(grid)] if (u, v) not in seen]

def network():
    """Neurons and connections, in the order of the parameters that the authors store."""
    spec = json.load(open(os.path.join(DATA, "fib25-fib19_v2.2.json")))
    columns = [(u, v) for u in range(-RADIUS, RADIUS + 1) for v in range(-RADIUS, RADIUS + 1) if abs(u + v) <= RADIUS]
    index, cell_type = {}, []
    names = [n["name"] for n in spec["nodes"]]
    place = {}
    for t, n in enumerate(spec["nodes"]):
        a, b = n["pattern"][1]
        place[n["name"]] = [(u, v) for u, v in columns if u % a == 0 and v % b == 0]
        for u, v in place[n["name"]]:
            index[n["name"], u, v] = len(cell_type); cell_type.append(t)
    post, pre, count_id, type_id, signs, counts = [], [], [], [], [], []
    for e in spec["edges"]:
        found = False
        for (du, dv), n in (fill_hull(e["offsets"]) if len(e["offsets"]) >= 3 else e["offsets"]):
            pairs = [(index[e["tar"], u + du, v + dv], index[e["src"], u, v]) for u, v in place[e["src"]] if (e["tar"], u + du, v + dv) in index]
            if pairs:
                found = True
                post += [p[0] for p in pairs]; pre += [p[1] for p in pairs]
                count_id += [len(counts)]*len(pairs); type_id += [len(signs)]*len(pairs); counts.append(n)
        if found: signs.append((e["src"], e["alpha"]))
    out = {n: {s for a, s in signs if a == n} for n in names}
    excitatory = np.array([out[n] == {1} for n in names])
    return dict(cell_type=np.array(cell_type), post=np.array(post), pre=np.array(pre), count_id=np.array(count_id), type_id=np.array(type_id),
                signs=np.array([s for _, s in signs]), counts=np.array(counts), excitatory=excitatory[np.array(cell_type)],
                photoreceptor=np.isin(np.array(cell_type), [names.index(n) for n in spec["input_units"]]),
                classes=(int(excitatory.sum()), sum(o == {-1} for o in out.values()), [n for n in names if len(out[n]) == 2]))

def parameters(k):
    import torch
    with zipfile.ZipFile(os.path.join(DATA, "results_pretrained_models.zip")) as z:
        d = torch.load(io.BytesIO(z.read(f"results/flow/0000/{k:03d}/best_chkpt")), map_location="cpu", weights_only=True)["network"]
    return {a: b.numpy().astype(float) for a, b in d.items()}

def leading(A, which, ncv=30, v0=None):
    v0 = np.ones(A.shape[0]) if v0 is None else v0
    for m in (ncv, 4*ncv):                              # a larger subspace if the iteration does not converge
        try: return float(sla.eigs(A, k=1, which=which, ncv=m, maxiter=60, tol=1e-5, v0=v0, return_eigenvectors=False)[0].real)
        except sla.ArpackNoConvergence: pass
    return np.nan

def equilibrium(W, u, x):
    """Newton's method for x = W relu(x) + u."""
    residual = lambda y: -y + W @ np.maximum(y, 0) + u
    for _ in range(40):
        r = residual(x); size = np.abs(r).max()
        if size < 1e-9: break
        step = sla.gmres(sp.identity(len(x), format="csr") - W @ sp.diags((x > 0).astype(float)), r, rtol=1e-8, restart=80, maxiter=6)[0]
        s = 1.0
        while s > 1/64 and np.abs(residual(x + s*step)).max() >= size*(1 - 0.1*s): s /= 2
        x = x + s*step
    return x, np.abs(residual(x)).max()

def analyze(k):
    d, n = parameters(k), len(NET["cell_type"]); ex = NET["excitatory"]
    assert np.array_equal(d["edges_sign"], NET["signs"]) and np.allclose(np.exp(d["edges_syn_count"]), NET["counts"], atol=1e-3)
    w = (d["edges_sign"]*np.maximum(d["edges_syn_strength"], 0))[NET["type_id"]]*np.exp(d["edges_syn_count"])[NET["count_id"]]
    W = sp.csr_matrix((w, (NET["post"], NET["pre"])), shape=(n, n))
    tau, b = d["nodes_time_const"][NET["cell_type"]], d["nodes_bias"][NET["cell_type"]]
    u = b + GRAY*NET["photoreceptor"]
    x = np.stack([b, 5*np.random.default_rng(k).random(n)], 1).astype(np.float32)
    h = 0.0015; W32, u32, gain = W.astype(np.float32), u[:, None].astype(np.float32), (h/tau).astype(np.float32)[:, None]
    for _ in range(1700): x += gain*(-x + W32 @ np.maximum(x, 0) + u32)          # 2.55 s
    e, residual = equilibrium(W, u, x[:, 0].astype(float))
    a = np.flatnonzero(e > 0); ae = a[ex[a]]
    J = sp.diags(1/tau[a]) @ (W[a][:, a] - sp.identity(len(a)))
    check = leading(J, "LR", 60, np.random.default_rng(1).standard_normal(len(a)))        # second computation of the same eigenvalue
    return [k, leading(W[ex][:, ex], "LM"), residual, len(a)/n, leading(J, "LR"), leading(W[ae][:, ae], "LM"), check, *np.abs(x).max(0)]

if __name__ == "__main__":
    if not os.path.exists(RESULTS):
        for v in ("OMP_NUM_THREADS", "VECLIB_MAXIMUM_THREADS"): os.environ[v] = "1"
        NET = network(); print("neurons", len(NET["cell_type"]), "connections", len(NET["post"]), "connection types", len(NET["signs"]), "excitatory, inhibitory, both:", NET["classes"])
        with multiprocessing.get_context("fork").Pool(10) as pool:
            rows = []
            for row in pool.imap_unordered(analyze, range(50)): rows.append(row); print(" ".join("%.4g" % v for v in row), flush=True)
        os.makedirs(os.path.dirname(RESULTS), exist_ok=True)
        np.savetxt(RESULTS, sorted(rows), delimiter=",", header=HEADER, comments="", fmt="%.10g")
    R = np.genfromtxt(RESULTS, delimiter=",", names=True)
    print(R.dtype.names); [print(n, "min %.4g median %.4g max %.4g" % (R[n].min(), np.median(R[n]), R[n].max())) for n in R.dtype.names]
    plt.rcParams.update({"text.usetex": True, "font.family": "serif", "font.serif": ["Computer Modern Roman"],
                         "text.latex.preamble": r"\usepackage{amsmath,amssymb,amsfonts}",
                         "font.size": 10, "axes.labelsize": 10, "xtick.labelsize": 9, "ytick.labelsize": 9})
    good = (R["equilibrium_residual"] < 1e-6) & (np.fmax(R["abscissa"], R["abscissa_check"]) < 0)     # nan: no convergence
    order = np.argsort(R["radius_excitatory"]); s = np.arange(1, 51)
    print("radius > 1:", (R["radius_excitatory"] > 1).sum(), "| locally stable equilibrium found:", good.sum(), "| of these with active radius > 1:", (good & (R["radius_active_excitatory"] > 1)).sum(), "| others:", R["model"][~good])
    fig, ax = plt.subplots(figsize=(6.3, 2.5))
    ax.axhline(1, color="#4d4d4d", linewidth=0.9, linestyle="--")
    ax.plot(s, R["radius_excitatory"][order], "o", color="#006CD4", markersize=4, label="all excitatory neurons")
    g = good[order]; ax.plot(s[g], R["radius_active_excitatory"][order][g], "^", color="#d35000", markersize=4, label="active excitatory neurons at the equilibrium")
    ax.set_xlim(0, 51); ax.set_ylim(0, 1.9); ax.set_xticks([1, 10, 20, 30, 40, 50]); ax.set_yticks([0, 0.5, 1, 1.5])
    ax.set_xlabel("trained model, in the order of the spectral radius"); ax.set_ylabel("spectral radius")
    ax.legend(frameon=False, fontsize=9, loc="lower right")
    for q in ("top", "right"): ax.spines[q].set_visible(False)
    fig.tight_layout(pad=0.3)
    fig.savefig(os.path.join(OUTDIR, "fly-visual-system-stability.pdf"))
