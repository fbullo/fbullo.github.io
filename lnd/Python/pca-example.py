# Python script of the textbook "Lectures on Neural Dynamics",
# by Francesco Bullo, https://fbullo.github.io/lnd

# Libraries
import numpy as np; import matplotlib.pyplot as plt; from sklearn.decomposition import PCA
plt.rcParams.update({"text.usetex": True, "font.family": "serif", "font.serif": ["Computer Modern Roman"]})

# Define the requested colors from darker to lighter shades
blues = ['#002447', '#003c76', '#0055A4', '#006CD4', '#0085ff', '#239cff', '#58b1ff']
oranges = ['#471b00', '#752d00', '#a43e00', '#d35000', '#ff6100', '#ff7f1a', '#ff9b56']

# Generate a cloud of points from a non-isotropic Gaussian distribution in 2D
mean = [0, 0]
cov = [[2, 1], [1, 1.25]]  # Non-isotropic covariance matrix
points = np.random.multivariate_normal(mean, cov, 300)

# Perform PCA
pca = PCA(n_components=2).fit(points)
eigenvalues = pca.explained_variance_
eigenvectors = pca.components_

# Normalize eigenvectors for consistent scaling
direction1 = eigenvectors[0] * np.sqrt(eigenvalues[0])
direction2 = eigenvectors[1] * np.sqrt(eigenvalues[1])

# Function to plot PCA directions
def plot_pca_directions(points, eigenvectors, eigenvalues, filename):
    fig, ax = plt.subplots(figsize=(6, 6))
    rangeX, rangeY = 4, 3

    # Scatter plot of points
    ax.scatter(points[:, 0], points[:, 1], color=blues[4], s=6, alpha=0.9, label="Data points")

    # Draw a unit circle for reference
    theta = np.linspace(0, 2 * np.pi, 100)
    ax.plot(np.cos(theta), np.sin(theta), color='gray', linestyle='--', linewidth=1)

    # Quiver plot for PCA directions
    ax.quiver(0, 0, direction1[0], direction1[1], color=oranges[3], angles='xy', scale_units='xy', scale=1, label=r'$\lambda_1$ direction')
    ax.quiver(0, 0, direction2[0], direction2[1], color=blues[3], angles='xy', scale_units='xy', scale=1, label=r'$\lambda_2$ direction')

    # Set plot properties
    ax.set_xlim([-rangeX, rangeX]);  ax.set_ylim([-rangeY, rangeY]);  ax.set_aspect('equal')
    ax.legend();  plt.xlabel(r"$X$");  plt.ylabel(r"$Y$")
    plt.title(r"PCA of point cloud: $\lambda_1$ and $\lambda_2$ directions")
    plt.tight_layout();  plt.savefig(filename, bbox_inches='tight');  plt.close()

# Function to plot PCA projections
def plot_pca_projection(points, eigenvectors, filename):
    fig, ax = plt.subplots(figsize=(6, 6))
    rangeX, rangeY = 4, 3

    # Compute projections
    projection = np.dot(points, eigenvectors[0])

    # Scatter plot of all points
    ax.scatter(points[:, 0], points[:, 1], color=blues[4], alpha=0.9, label="All points", s=6)

    # Highlight first 10 points
    ax.scatter(points[:10, 0], points[:10, 1], color=oranges[3], label="First 10 points", s=25)

    # Projection of first 10 points onto first principal component
    projected_points = np.outer(projection[:10], eigenvectors[0])
    ax.scatter(projected_points[:, 0], projected_points[:, 1], color=blues[3], label="Projection of first 10 points", s=25, marker="s")

    # Set plot properties
    ax.set_xlim([-rangeX, rangeX]); ax.set_ylim([-rangeY, rangeY]); ax.set_aspect('equal')
    ax.legend(); plt.xlabel(r"$X$");  plt.ylabel(r"$Y$")
    plt.title(r"Projection along the first principal component")
    plt.tight_layout(); plt.savefig(filename, bbox_inches='tight');  plt.close()

# Generate and save the plots
plot_pca_directions(points, eigenvectors, eigenvalues, 'pca-example-dir.pdf')
plot_pca_projection(points, eigenvectors, 'pca-example-proj.pdf')



