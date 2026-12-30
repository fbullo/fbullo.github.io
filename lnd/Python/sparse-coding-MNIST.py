# Python script of the textbook "Lectures on Neural Dynamics",
# by Francesco Bullo, https://fbullo.github.io/lnd

import numpy as np; import matplotlib.pyplot as plt; from sklearn.datasets import fetch_openml
from sklearn.decomposition import MiniBatchDictionaryLearning
plt.rcParams.update({"text.usetex": True, "font.family": "serif", "font.serif": ["Computer Modern Roman"] })

# Load MNIST dataset
mnist = fetch_openml('mnist_784', version=1, as_frame=False, parser='liac-arff')
X_train = mnist.data.astype(np.float32) / 255.0  # Normalize pixel values to [0,1]

# Define image parameters
img_size = 28  # Original image size
quad_size = img_size // 2  # Quadrant size (14x14)

# Reshape images for quadrant extraction
X_train_images = X_train.reshape(-1, img_size, img_size)

# Extract four quadrants
quadrants = {
    "top_left": X_train_images[:, :quad_size, :quad_size],
    "top_right": X_train_images[:, :quad_size, quad_size:],
    "bottom_left": X_train_images[:, quad_size:, :quad_size],
    "bottom_right": X_train_images[:, quad_size:, quad_size:],
}

# Flatten quadrants for dictionary learning
for key in quadrants:
    quadrants[key] = quadrants[key].reshape(len(X_train), -1)  # Flatten each quadrant

# Dictionary Learning Parameters
n_components = 64  # Number of dictionary elements per quadrant
max_iter = 2  # Number of passes over the images
alpha = 1  # Regularization parameter
random_state = 42

# Train a dictionary learning model for the full image
dict_learner_full = MiniBatchDictionaryLearning(n_components=n_components, alpha=alpha, max_iter=max_iter, random_state=random_state)
dictionary_full = dict_learner_full.fit(X_train).components_

# Train separate dictionary learning models for each quadrant
dictionaries = {}
for key in quadrants:
    dict_learner = MiniBatchDictionaryLearning(n_components=n_components, alpha=alpha, max_iter=max_iter, random_state=random_state)
    dictionaries[key] = dict_learner.fit(quadrants[key]).components_  # Learned dictionary

# Visualize the learned dictionary for full images
dictionary_images_full = dictionary_full.reshape(n_components, img_size, img_size)
fig, axes = plt.subplots(8, 8, figsize=(8, 8))
for i, ax in enumerate(axes.flat):
    ax.imshow(dictionary_images_full[i], cmap="gray")
    ax.axis("off")
plt.suptitle("Learned Sparse Coding Dictionary for MNIST Dataset", fontsize=14, y=0.92)
plt.savefig("sparse-coding-MNIST.pdf", bbox_inches="tight")
plt.close()

# Visualize learned dictionaries for quadrants
fig, axes = plt.subplots(8, 8, figsize=(8, 8))
all_dictionary_images = []
for key in quadrants.keys():
    dictionary_images = dictionaries[key].reshape(n_components, quad_size, quad_size)
    all_dictionary_images.extend(dictionary_images)

for i, ax in enumerate(axes.flat):
    ax.imshow(all_dictionary_images[i], cmap="gray")
    ax.axis("off")

plt.suptitle("Learned sparse dictionaries for MNIST quadrants", fontsize=14, y=0.92)
plt.savefig("sparse-coding-MNIST-quadrants.pdf", bbox_inches="tight")
plt.close()
