# Python script of the textbook "Lectures on Neural Dynamics",
# by Francesco Bullo, https://fbullo.github.io/lnd

# Libraries
import numpy as np; import matplotlib.pyplot as plt; from scipy.spatial import Voronoi, voronoi_plot_2d
from sklearn.cluster import KMeans
plt.rcParams.update({"text.usetex": True, "font.family": "serif", "font.serif": ["Computer Modern Roman"] })


# Define the requested colors from darker to lighter shades
blues = ['#002447', '#003c76', '#0055A4', '#006CD4', '#0085ff', '#239cff', '#58b1ff']
oranges = ['#471b00', '#752d00', '#a43e00', '#d35000', '#ff6100', '#ff7f1a', '#ff9b56']

# Generate a cloud of 300 points from a Gaussian distribution in 2D
mean = [0, 0]; cov = [[2, 1], [1, 1]]
points = np.random.multivariate_normal(mean, cov, 1000)

# Solve k-means problem
kmeans = KMeans(n_clusters=16, random_state=0, n_init=10).fit(points)
centers = kmeans.cluster_centers_

# Create Voronoi diagram
fig, ax = plt.subplots(figsize=(6, 6))
vor = Voronoi(centers)

# Plot Voronoi diagram without showing vertices
voronoi_plot_2d(vor, ax=ax, show_vertices=False, line_colors=blues[2], line_width=1.5, line_alpha=0.8)

# Scatter plot of all points in light blue
ax.scatter(points[:, 0], points[:, 1], color=blues[4], s=8, alpha=0.9, label="data points")

# Plot Voronoi centers in orange
ax.scatter(centers[:, 0], centers[:, 1], color=oranges[3], s=60, label="Voronoi centers")

# Set plot properties
ax.set_xlim([-5, 5]); ax.set_ylim([-5, 5])
ax.set_aspect('equal', 'box'); plt.xlabel("$X$"); plt.ylabel("$Y$"); plt.legend()
plt.title("Voronoi partition of $k$-means clustering")

# Save image
fig.savefig("clustering-example.pdf", bbox_inches='tight'); plt.close()
