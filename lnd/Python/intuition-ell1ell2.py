# Python script of the textbook "Lectures on Neural Dynamics",
# by Francesco Bullo, https://fbullo.github.io/lnd

import matplotlib.pyplot as plt
import numpy as np
from matplotlib.patches import Polygon

# Define the requested colors from darker to lighter shades
blues = ['#002447', '#003c76', '#0055A4', '#006CD4', '#0085ff', '#239cff', '#58b1ff']
oranges = ['#471b00', '#752d00', '#a43e00', '#d35000', '#ff6100', '#ff7f1a', '#ff9b56']

# Choose colors:
# For the disks, we use shades of blue.
# For the line, we use a dark orange.
line_color = oranges[3]  # Dark orange

# LaTeX settings for fonts (optional)
plt.rcParams.update({"text.usetex": True, "font.family": "serif", "font.serif": ["Computer Modern Roman"]})

# Create the figure and subplots
fig, axs = plt.subplots(1, 2, figsize=(14, 7))

# Define the line: y = 1 - (2/3)x
x_vals = np.linspace(-2, 2, 400)
y_line = 1 - (2/3) * x_vals

##############################
# Left Image: ℓ1 Norm (Diamond Shapes)
##############################

# Radii for the ℓ1 disks
radii_ell1 = [0.5, 1]
# Use two shades of blue for the diamonds
colors_ell1 = [blues[2], blues[3]]

for radius, color in zip(radii_ell1, colors_ell1):
    # Define diamond vertices for the ℓ1 norm at given radius
    diamond = np.array([
        [radius, 0],
        [0, radius],
        [-radius, 0],
        [0, -radius]
    ])
    axs[0].add_patch(Polygon(diamond, closed=True, fill=None, edgecolor=color, linewidth=2))

# Plot the line on the left subplot with dark orange color
axs[0].plot(x_vals, y_line, linestyle='--', linewidth=2, color=line_color)

# Add text label for ℓ1
axs[0].text(.5, 1, r'$\ell_1$', fontsize=32, color='black')

##############################
# Right Image: ℓ2 Norm (Circles)
##############################

# Change the ℓ2 radii to be 1.5/sqrt{13} and 3/sqrt{13}
r_inner = 1.5 / np.sqrt(13)
r_outer = 3 / np.sqrt(13)
radii_ell2 = [r_inner, r_outer]
# Use two different shades of blue for the circles
colors_ell2 = [blues[2], blues[3]]

theta = np.linspace(0, 2 * np.pi, 300)
for radius, color in zip(radii_ell2, colors_ell2):
    x_circle = radius * np.cos(theta)
    y_circle = radius * np.sin(theta)
    axs[1].plot(x_circle, y_circle, color=color, linewidth=2)

# Plot the line on the right subplot with dark orange color
axs[1].plot(x_vals, y_line, linestyle='--', linewidth=2, color=line_color)

# Add text label for ℓ2
axs[1].text(-.5, 1, r'$\ell_2$', fontsize=32, color='black')

##############################
# Remove the box frame, ticks, and add custom axes with arrowheads
##############################
arrow_size = 10  # Increase arrow marker size

for ax in axs:
    # Remove the top and right spines
    ax.spines['top'].set_visible(False)
    ax.spines['right'].set_visible(False)
    
    # Position the bottom and left spines at zero
    ax.spines['bottom'].set_position('zero')
    ax.spines['left'].set_position('zero')
    
    # Remove ticks and tick labels
    ax.set_xticks([])
    ax.set_yticks([])
    
    # Add arrowheads using the same blue color from our palette
    ax.plot(1, 0, marker='>', markersize=arrow_size, color=blues[0],
            transform=ax.get_yaxis_transform(), clip_on=False)
    ax.plot(0, 1, marker='^', markersize=arrow_size, color=blues[0],
            transform=ax.get_xaxis_transform(), clip_on=False)
    
    # Set custom axis limits
    ax.set_xlim(-1.1, 1.2)
    ax.set_ylim(-1.1, 1.2)

# Save the figure to a file and close the plot
plt.tight_layout()
plt.savefig("intuition-ell1ell2.pdf", bbox_inches="tight")
plt.close()


