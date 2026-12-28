# Python script of the textbook "Lectures on Neural Dynamics",
# by Francesco Bullo, https://fbullo.github.io/lnd

import numpy as np; from scipy.integrate import solve_ivp; import matplotlib.pyplot as plt
plt.rcParams.update({"text.usetex": True, "font.family": "serif", 
                     "font.serif": ["Computer Modern Roman"]})

# Constants and random data
T = 20; n = 6; m = 3; eps1 = .1; eps2 = .1; eps1_eps2 = eps1 * eps2; np.random.seed(0)
U = np.random.randn(n, T); U -= U.mean(axis=1, keepdims=True)
Y0 = np.random.randn(m, T); W0 = np.random.randn(m, n)
Q = np.random.randn(m, m); M0 = -Q @ Q.T  # Negative definite M0

# Flatten/unflatten utilities
def flatten_all(Y, M, W): 
    return np.concatenate([Y.flatten(), M.flatten(), W.flatten()])
def unflatten_all(z):
    Y = z[:m*T].reshape((m, T)); M = z[m*T:m*T + m*m].reshape((m, m))
    W = z[m*T + m*m:].reshape((m, n)); return Y, M, W

# ODE for three time-scales similarity matching network
def dynamics(t, z):
    Y, M, W = unflatten_all(z)
    dY = -(4/T) * (-W @ U - M @ Y) / eps1_eps2
    dM = (-2*M - (2/T) * Y @ Y.T) / eps2
    dW = -4*W + (4/T) * Y @ U.T
    return flatten_all(dY, dM, dW)

# Solve ODE
t_span = (0, 3); t_eval = np.linspace(*t_span, 300)
z0 = flatten_all(Y0, M0, W0)
sol = solve_ivp(dynamics, t_span, z0, t_eval=t_eval, method='Radau')

# Extract solution trajectories
Y_traj, M_traj, W_traj = [], [], []
for zi in sol.y.T:
    Y, M, W = unflatten_all(zi)
    Y_traj.append(Y); M_traj.append(M); W_traj.append(W)
Y_traj = np.array(Y_traj)

# Compute Frobenius norm of U^T U - Y^T Y(t) over time
UTU = U.T @ U
frobenius_errors = [np.linalg.norm(UTU - Y.T @ Y, ord='fro') for Y in Y_traj]

# PCA projection of U onto a 3-dimensional subspace for comparison
U_centered = U - U.mean(axis=1, keepdims=True)
U_U, _, _ = np.linalg.svd(U_centered @ U_centered.T)
P3 = U_U[:, :3]; Uproj = P3.T @ U
Uproj_diff = np.linalg.norm(UTU - Uproj.T @ Uproj, ord='fro')

# Plot Frobenius norm over time with PCA reference
plt.figure(figsize=(7, 4))
plt.plot(sol.t, frobenius_errors, color='#0085ff', 
         label=r"$\|U^\top U - Y^\top(t) Y(t)\|_F$")
plt.axhline(Uproj_diff, color='#d35000', linestyle='--',
            label=r"$\|U^\top U - U_{\mathrm{PCA}}^\top U_{\mathrm{PCA}}\|_F$")
plt.xlabel("Time"); plt.xlim(0, 3); plt.ylim(10, 60)
plt.grid(True); plt.legend()
plt.savefig("simMatch.pdf", bbox_inches="tight"); plt.close()
