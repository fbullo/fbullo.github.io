# Python script of the textbook "Lectures on Neural Dynamics",
# by Francesco Bullo, https://fbullo.github.io/lnd

import numpy as np
import matplotlib.pyplot as plt
plt.rcParams.update({"text.usetex": True, "font.family": "serif", "font.serif": ["Computer Modern Roman"] })


# Define the x range
x = np.linspace(-3, 3, 1000)

# Define alpha values (scaling parameters)
alphas = [0.2, 0.5, 1.0, 2.0, 5.0]

# Your preferred shades of blue
blues = ['#002447', '#003c76', '#0055A4', '#006CD4', '#0085ff', '#239cff', '#58b1ff']

# Create the figure and axis
plt.figure(figsize=(8, 3))

# Plot each scaled tanh function
for i, alpha in enumerate(alphas):
    y = np.tanh(alpha * x)
    plt.plot(x, y, color=blues[i], linewidth=1, 
             label=rf'$\alpha$ = {alpha}', alpha=0.8)

# Customize the plot
plt.xlabel(r'$x$', fontsize=14)
plt.ylabel(r'$\tanh_{\alpha}(x)$', fontsize=14)

# Add grid
plt.grid(True, alpha=0.3, linestyle='--')

# Set axis limits
plt.xlim(-3, 3)
plt.ylim(-1.05, 1.05)

# Add horizontal lines at y = ±1 for reference
# plt.axhline(y=1, color='gray', linestyle=':', alpha=0.5)
# plt.axhline(y=-1, color='gray', linestyle=':', alpha=0.5)
plt.axhline(y=0, color='gray', linestyle='-', alpha=0.3)
plt.axvline(x=0, color='gray', linestyle='-', alpha=0.3)

# Customize legend
plt.legend(loc='upper left', frameon=True, fontsize=11)

# Add arrow-style annotations
arrow_color = '#752d00'
text_color = arrow_color  

plt.text(.5, 0.5, "increasing $\\alpha$", 
         ha="center", va="center", rotation=-40, size=10, color=text_color, 
         bbox=dict(boxstyle="larrow,pad=0.3", fc="none", ec=arrow_color, lw=1.5, alpha=0.7))

# Adjust layout and display
plt.savefig('tanh-illustration.pdf', bbox_inches='tight')
