# Python script of the textbook "Lectures on Neural Dynamics",
# by Francesco Bullo, https://fbullo.github.io/lnd

import numpy as np
import matplotlib.pyplot as plt

# Enable LaTeX rendering for mathematical text
plt.rcParams.update({"text.usetex": True, "font.family": "serif", "font.serif": ["Computer Modern Roman"]})

# Function to compute mutual coherence
def mutual_coherence(A):
    A_normalized = A / np.linalg.norm(A, axis=0)  # Normalize columns
    G = np.abs(np.dot(A_normalized.T, A_normalized))  # Gram matrix (absolute values)
    np.fill_diagonal(G, 0)  # Ignore diagonal (self-inner products)
    return np.max(G)  # Maximum off-diagonal element

# Function to plot vectors
def plot_vectors(A, ax, title, mu, color):
    origin = np.zeros((2, A.shape[1]))  # Origin points for quiver

    # Plot unit circle
    theta = np.linspace(0, 2 * np.pi, 100)
    ax.plot(np.cos(theta), np.sin(theta), color='gray', linestyle='-', linewidth=1, zorder=2)

    # Grid and axes
    ax.grid(True, zorder=1)  # Ensure grid is below vectors
    ax.axhline(0, color='gray', linewidth=0.5, zorder=3)
    ax.axvline(0, color='gray', linewidth=0.5, zorder=3)

    # Plot vectors
    ax.quiver(origin[0], origin[1], A[0], A[1], angles='xy', scale_units='xy', scale=1, color=color, zorder=4)
    
    # Set plot ranges
    ax.set_xlim(-1.1, 1.1)
    ax.set_ylim(-0.1, 1.1)
    
    # Set ticks every 0.5 for both axes
    ax.set_xticks(np.arange(-1.0, 1.1, 0.5))
    ax.set_yticks(np.arange(0.0, 1.1, 0.5))
    
    ax.set_aspect('equal')
    ax.set_title(f"{title}\n$\\mu(\\Psi) = {mu:.4f}$", fontsize=14) 

# Define the requested colors from darker to lighter shades
blues = ['#002447', '#003c76', '#0055A4', '#006CD4', '#0085ff', '#239cff', '#58b1ff']
vector_color = blues[3]  # Using blues[3] as requested

# Low coherence matrix with specific angles
theta_low = np.array([0, np.pi/4, np.pi/2, 3*np.pi/4])
A_low = np.array([np.cos(theta_low), np.sin(theta_low)])

# High coherence matrix with random angles
np.random.seed(40)  # For reproducibility
theta_high_random = np.random.uniform(0, np.pi, 4)
A_high = np.array([np.cos(theta_high_random), np.sin(theta_high_random)])

# Compute mutual coherence
mu_low = mutual_coherence(A_low)
mu_high = mutual_coherence(A_high)

# Plotting both matrices
fig, axs = plt.subplots(1, 2, figsize=(12, 6))

# Plot low coherence matrix
plot_vectors(A_low, axs[1], "Minimum coherence matrix", mu_low, vector_color)

# Plot high coherence matrix with random angles
plot_vectors(A_high, axs[0], "Randomly-generated matrix with high coherence", mu_high, vector_color)

# Save the plot as a tight PDF without showing it
plt.tight_layout()
plt.savefig('mutualCoherence.pdf', format='pdf', bbox_inches='tight')
