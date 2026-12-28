# Python script of the textbook "Lectures on Neural Dynamics",
# by Francesco Bullo, https://fbullo.github.io/lnd

import numpy as np
import matplotlib.pyplot as plt

# Enable LaTeX rendering for text and use a "serif" font.
plt.rcParams.update({
    "text.usetex": True,
    "font.family": "serif",
    "font.serif": ["Computer Modern Roman"]
})

# ---------------------------
# 1. Define the 2x2 matrix C
# ---------------------------
C = np.array([[1.0, 0.3],
              [0.3, 0.6]])

# ------------------------------------------------
# 2. Helper function to compute the Oja flow field
# ------------------------------------------------
def compute_oja_flow(C, x_vals, y_vals):
    """
    Returns meshgrids X, Y and the corresponding
    vector field U, V for F(x) = Cx - (x^T C x) x.
    """
    X, Y = np.meshgrid(x_vals, y_vals)
    U = np.zeros_like(X)
    V = np.zeros_like(X)
    for i in range(X.shape[0]):
        for j in range(X.shape[1]):
            x_vec = np.array([X[i, j], Y[i, j]])
            Fx = C @ x_vec - (x_vec.T @ C @ x_vec) * x_vec
            U[i, j] = Fx[0]
            V[i, j] = Fx[1]
    return X, Y, U, V

# ------------------------------------------------------------
# 3. FIRST FIGURE: Full domain from -1.75 to 1.75 in both axes
# ------------------------------------------------------------
x_vals = np.linspace(-1.75, 1.75, 50)
y_vals = np.linspace(-1.75, 1.75, 50)
X, Y, U, V = compute_oja_flow(C, x_vals, y_vals)

# Compute speeds and line widths
speed = np.sqrt(U**2 + V**2)
speed_max = speed.max() if speed.max() != 0 else 1.0
lw = 0.3 + 1.7 * speed / speed_max

fig, ax = plt.subplots(figsize=(6, 6))
ax.set_aspect('equal', 'box')
ax.grid(True)

# Streamplot
ax.streamplot(X, Y, U, V, color='#0085ff', density=2.5,
              arrowsize=1.2, linewidth=lw)

# Origin dot
ax.plot(0, 0, 'ko', markersize=3)

# Unit circle (dashed)
theta = np.linspace(0, 2*np.pi, 200)
ax.plot(np.cos(theta), np.sin(theta), 'k--', linewidth=1)

# Eigenvectors
vals, vecs = np.linalg.eig(C)
for i in range(2):
    v = vecs[:, i]
    v_norm = v / np.linalg.norm(v)
    ax.plot(v_norm[0], v_norm[1], 'ko', markersize=3)
    ax.plot(-v_norm[0], -v_norm[1], 'ko', markersize=3)

# Add the label "v1" to the right of the point (0.88, 0.47)
ax.text(0.98, 0.47, r'$v_1$', 
          fontsize=18, 
          color='black', 
          ha='left', 
          va='center',
          bbox=dict(facecolor='white', edgecolor='none', alpha=0.75))

ax.text(0.1, 0, r'$0$', fontsize=18, color='black', ha='left', va='center', bbox=dict(facecolor='white', edgecolor='none', alpha=0.75))
ax.text(-0.37, .88, r'$v_2$', fontsize=18, color='black', ha='left', va='center', bbox=dict(facecolor='white', edgecolor='none', alpha=0.75))

    
ax.set_xlabel(r'$x_1$')
ax.set_ylabel(r'$x_2$')
ax.set_title(r'Oja flow: $f_{\mathrm{Oja}}(x) = Cx - (x^\top C\, x)\, x$ ')

plt.savefig('oja-streamplot.pdf', bbox_inches='tight')


# ---------------------------------------------------------
# 4. SECOND FIGURE: Only the first quadrant, [0,1.75] x [0,1.75]
# ---------------------------------------------------------
x_vals_q = np.linspace(0, 1.75, 50)
y_vals_q = np.linspace(0, 1.75, 50)
Xq, Yq, Uq, Vq = compute_oja_flow(C, x_vals_q, y_vals_q)

# Compute speeds and line widths again
speed_q = np.sqrt(Uq**2 + Vq**2)
speed_q_max = speed_q.max() if speed_q.max() != 0 else 1.0
lw_q = 0.3 + 1.7 * speed_q / speed_q_max

fig_q, ax_q = plt.subplots(figsize=(6, 6))
ax_q.set_aspect('equal', 'box')

# Draw the x-axis and y-axis in black
ax_q.axhline(y=0, color='k', linewidth=1)
ax_q.axvline(x=0, color='k', linewidth=1)

# Streamplot in the first quadrant
ax_q.streamplot(Xq, Yq, Uq, Vq, color='#0085ff', density=2.5,
                arrowsize=1.2, linewidth=lw_q)

# We can still plot the origin dot (though it is at the lower-left corner now).
ax_q.plot(0, 0, 'ko', markersize=3)

# You could plot part of the unit circle that lies in the first quadrant,
# but let's keep it consistent (it may partially appear).
ax_q.plot(np.cos(theta), np.sin(theta), 'k--', linewidth=1)

# Eigenvectors in the first quadrant (if they exist in the domain)
for i in range(2):
    v = vecs[:, i]
    v_norm = v / np.linalg.norm(v)
    # We'll plot them only if they're in [0,1.75] range
    if 0 <= v_norm[0] <= 1.75 and 0 <= v_norm[1] <= 1.75:
        ax_q.plot(v_norm[0], v_norm[1], 'ko', markersize=4)
    if 0 <= -v_norm[0] <= 1.75 and 0 <= -v_norm[1] <= 1.75:
        ax_q.plot(-v_norm[0], -v_norm[1], 'ko', markersize=4)

# Add the label "v1" to the right of the point (0.88, 0.47)
ax_q.text(0.93, 0.47, r'$v_1$', 
          fontsize=18, 
          color='black', 
          ha='left', 
          va='center',
          bbox=dict(facecolor='white', edgecolor='none', alpha=0.75))
        
# Set axis limits explicitly to emphasize the quadrant
ax_q.set_xlim(0, 1.5)
ax_q.set_ylim(0, 1.5)

ax_q.set_xlabel(r'$x_1$')
ax_q.set_ylabel(r'$x_2$')
ax_q.set_title(r'Oja flow for nonnegative $C$ (first quadrant)')



# Save the second figure
plt.savefig('oja-streamplot-quadrant.pdf', bbox_inches='tight')


