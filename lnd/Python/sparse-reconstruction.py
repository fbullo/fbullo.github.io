# Python script of the textbook "Lectures on Neural Dynamics",
# by Francesco Bullo, https://fbullo.github.io/lnd

import numpy as np; import random; import matplotlib.pyplot as plt
from scipy.integrate import solve_ivp
plt.rcParams.update({"text.usetex": True,"font.family": "serif","font.serif": ["Computer Modern Roman"],
    "axes.prop_cycle": plt.cycler(color=["#1f77b4", "#c85a00", "#2ca02c", "#d62728", "#9467bd", "#8c564b", "#c0479c", "#7f7f7f", "#85860f", "#0e8895"])})

# Activation Functions: Define threshold-based activation functions
def softt(x, thr): 
    """Soft-thresholding function: Applies a threshold and reduces the absolute value."""
    return np.where(np.abs(x) > thr, np.sign(x) * (np.abs(x) - thr), 0)

def relu(x, thr): 
    """ReLU activation function with threshold: Outputs (x - thr) for x > thr, otherwise 0."""
    return np.maximum(0, x - thr)

# RNN Dynamics: Define the two differential equations for network evolution
def FRN(t, x, F, Psi, u, thr): 
    """Firing Rate Network (FRN) evolution equation.
    Computes the time derivative of state x using:
       - `F` as the activation function
       - `Psi` as the dictionary matrix
       - `u` as the input signal
       - `thr` as the threshold for activation"""
    N = Psi.shape[1]; x = x.reshape(N, 1)  
    y = (-x + F((np.eye(N) - Psi.T @ Psi) @ x + (Psi.T @ u).reshape(N,1), thr)).reshape(N,)
    return y  

def HN(t, x, F, Psi, u, thr): 
    """Hopfield Network (HN), aka the Locally Competitive Algorithm in literature
    Computes the time derivative of state x using:
       - `F` as the activation function
       - `Psi` as the dictionary matrix
       - `u` as the input signal
       - `thr` as the threshold for activation"""
    N = Psi.shape[1]; x = x.reshape(N, 1) 
    y = (-x + (np.eye(N) - Psi.T @ Psi) @ F(x, thr) + Psi.T @ u).reshape(N,)
    return y

# Setup Parameters
M, N, s, std, thr, ti, tf = 256, 512, 5, 0.0062, 0.025, 0, 15  # System dimensions and parameters
sampler, y0 = random.sample(range(N), s), np.zeros((N,1))  # Choose `s` random dictionary entries
for k in sampler: 
    y0[k] = np.abs(np.random.randn())  # Assign random nonzero values to selected dictionary entries

# Dictionary Construction: Identity matrix augmented with sinusoidal basis vectors
Psi = np.eye(M, N)
Psi[:, 256:N] = np.sin(np.pi * np.linspace(0, 1, M)[:, None] * (np.arange(256, N) - 255))

# Normalize Dictionary: Ensures unit-norm basis vectors
norm_factors = np.linalg.norm(Psi, axis=0)  # Compute column-wise norms
norm_factors[norm_factors == 0] = 1  # Avoid division by zero for zero-norm columns
Psi /= norm_factors  # Normalize each column
eta, u = std * np.random.randn(M,1), Psi @ y0 + std * np.random.randn(M,1)  # noisy input signals

# Initial Conditions: Define sparse initial state with selected activations
x0 = np.zeros(N)
x0[[5, 15, 35, 25, 45, 55, 150, 350, 250, 450, 57, 1, 3, 2, 4, 405, 100]] = [
    1, 0.5, 0.7, 1, 1.2, 1.35, 0.2, 0.3, 1.1, 1.25, 1.45, 0.15, 0.8, 1.4, 1, 0.44, 0.6]

# Solve ODEs for FRN and HN networks using numerical integration
t_eval = np.linspace(ti, tf, 100)  # Time points for evaluation
sol_FRN = solve_ivp(FRN, (ti, tf), x0, args=(relu, Psi, u, thr), t_eval=t_eval)  # Solve FRN dynamics
sol_HN = solve_ivp(HN, (ti, tf), x0, args=(softt, Psi, u, thr), t_eval=t_eval)  # Solve HN dynamics

# Save Plot 1: Evolution of state variables over time
fig, axs = plt.subplots(1, 2, figsize=(18, 5))  # Create a 1x2 subplot layout
for i in range(N): 
    axs[0].plot(sol_FRN.t, sol_FRN.y[i])  # Plot FRN states
    axs[1].plot(sol_HN.t, sol_HN.y[i])  # Plot HN states
for k in range(N):  # Highlight initial active states with red crosses
    if y0[k] != 0:
        axs[0].plot(tf - 0.2, y0[k], marker='x', color='#0055A4')
        axs[1].plot(tf - 0.2, y0[k], marker='x', color='#0055A4')
axs[0].set_xlabel(r"Time (s)", fontsize=16), axs[0].set_ylabel(r"State", fontsize=16), axs[0].grid(True)
axs[1].set_xlabel(r"Time (s)", fontsize=16), axs[1].grid(True)
plt.savefig("sparse-reconstruction-1.pdf", bbox_inches="tight"), plt.close()

# Save Plot 2: Phase-space evolution for different initial conditions
np.random.seed(42)  # Ensure reproducibility of random initial conditions
fig, axs = plt.subplots(1, 2, figsize=(12, 5))
for _ in range(20):  # Generate and solve 20 different initial states
    x0_rand = np.random.uniform(low=0.1, high=1.4, size=N)
    sol_FR = solve_ivp(FRN, (ti, 20), x0_rand, args=(relu, Psi, u, thr), t_eval=np.linspace(0, 20, 100)).y
    if len(sampler) > 2:  # Ensure valid indices before plotting
        axs[0].plot(sol_FR[sampler[1], :], sol_FR[sampler[2], :], alpha=0.8)
    axs[1].plot(sol_FR[9, :], sol_FR[99, :], alpha=0.8)
axs[0].set_xlabel(r"State 1"), axs[0].set_ylabel(r"State 2"), axs[0].grid(True)
axs[1].set_xlabel(r"State 9"), axs[1].set_ylabel(r"State 99"), axs[1].grid(True)
plt.savefig("sparse-reconstruction-2.pdf", bbox_inches="tight"), plt.close()
