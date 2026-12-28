# Python script of the textbook "Lectures on Neural Dynamics",
# by Francesco Bullo, https://fbullo.github.io/lnd

import numpy as np
import matplotlib.pyplot as plt

# LaTeX settings for fonts
plt.rcParams.update({"text.usetex": True, "font.family": "serif", "font.serif": ["Computer Modern Roman"]})

# Define the requested colors from darker to lighter shades
blues = ['#002447', '#003c76', '#0055A4', '#006CD4', '#0085ff', '#239cff', '#58b1ff']
oranges = ['#471b00', '#752d00', '#a43e00', '#d35000', '#ff6100', '#ff7f1a', '#ff9b56']

# Choose the third blue for the vectors
vector_color = blues[3]  # '#0055A4'

# Set random seed for reproducibility
np.random.seed(42)

# Create vectors
dense_vector = np.random.uniform(-1, 1, 80)  # Dense vector with uniformly distributed entries in [-1, 1]

# Sparse vector: Random locations and values between -1 and +1
sparse_vector = np.zeros(80)
non_zero_indices = np.random.choice(80, size=6, replace=False)  # Randomly choose 6 indices
sparse_vector[non_zero_indices] = np.random.uniform(-1, 1, size=6)  # Random values in [-1, 1]

# Compressible vector: Sparse vector + small Gaussian noise
compressible_vector = sparse_vector + np.random.normal(0, 0.05, size=80)  # Small noise (mean=0, std=0.05)

# Plotting the vectors side by side
fig, axs = plt.subplots(1, 3, figsize=(18, 5))  # 1 row, 3 columns

# Common plot settings
x_range = range(1, 81)
y_limits = (-1, 1)

# Function to apply color to stem plot
def style_stem(stem_container, color):
    plt.setp(stem_container.markerline, marker='o', markersize=6, markerfacecolor=color, markeredgecolor=color)
    plt.setp(stem_container.stemlines, color=color)
    plt.setp(stem_container.baseline, color='k', linewidth=1)

# Dense vector
stem1 = axs[0].stem(x_range, dense_vector, basefmt="k-")
style_stem(stem1, vector_color)
axs[0].set_title('dense vector', fontsize=24)
axs[0].grid(True)
axs[0].set_xlim(1, 80)
axs[0].set_ylim(y_limits)

# Sparse vector
stem2 = axs[1].stem(x_range, sparse_vector, basefmt="k-")
style_stem(stem2, vector_color)
axs[1].set_title('sparse vector', fontsize=24)
axs[1].grid(True)
axs[1].set_xlim(1, 80)
axs[1].set_ylim(y_limits)

# Noisy sparse vector
stem3 = axs[2].stem(x_range, compressible_vector, basefmt="k-")
style_stem(stem3, vector_color)
axs[2].set_title('noisy sparse vector', fontsize=24) 
axs[2].grid(True)
axs[2].set_xlim(1, 80)
axs[2].set_ylim(y_limits)

# Save the figure as a tight PDF
plt.tight_layout()
plt.savefig('vector-sparse.pdf', format='pdf', bbox_inches='tight')

