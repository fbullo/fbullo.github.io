# Python script of the textbook "Lectures on Neural Dynamics",
# by Francesco Bullo, https://fbullo.github.io/lnd

import numpy as np
import matplotlib.pyplot as plt

# Set up LaTeX rendering
plt.rcParams.update({
    "text.usetex": True,
    "font.family": "serif",
    "font.serif": ["Computer Modern Roman"]
})

# Input range
x = np.linspace(-6, 6, 500)

# Softplus and ReLU
softplus = np.log1p(np.exp(x))  # numerically stable version
relu = np.maximum(0, x)

# Optional: derivative (sigmoid)
sigmoid = 1 / (1 + np.exp(-x))

# Plot
fig, ax = plt.subplots(figsize=(8, 3))
ax.plot(x, softplus, label=r"$\mathrm{softplus}(x) = \log(1 + e^x)$", linewidth=2)
ax.plot(x, relu, label=r"$\mathrm{relu}(x) = \max(0, x)$", linestyle='--', linewidth=2, color="#d35000")
ax.plot(x, sigmoid, label=r"$\frac{d}{dx} \mathrm{softplus}(x) = \sigma(x)$", linestyle='-.', linewidth=2, color="#2ca02c")

# Styling
ax.set_xlabel(r"$x$", fontsize=14)
ax.legend(fontsize=11)
ax.grid(True); ax.set_xlim(-6, 6); ax.set_ylim(-.1, 6)
plt.savefig("softplus-illustration.pdf", bbox_inches='tight')
