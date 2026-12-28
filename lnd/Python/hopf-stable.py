# Python script of the textbook "Lectures on Neural Dynamics",
# by Francesco Bullo, https://fbullo.github.io/lnd

# Libraries
import numpy as np; import matplotlib.pyplot as plt; import cvxpy as cp;
plt.rcParams.update({"text.usetex": True, "font.family": "serif", "font.serif": ["Computer Modern Roman"] })

# System definition
W = np.array([[0.0, 2.0], [-1.0, 0.0]])
b = np.array([1.0, -1.0])
w = 4; x2, x1 = np.mgrid[-w:w:100j, -w:w:100j]

# Nonlinear vector field: dx/dt = -x + W tanh(x) + b
f1 = -x1 + W[0, 0]*np.tanh(x1) + W[0, 1]*np.tanh(x2) + b[0]
f2 = -x2 + W[1, 0]*np.tanh(x1) + W[1, 1]*np.tanh(x2) + b[1]

# Streamplot: vector field and speed-based linewidth
w = 4  # domain half-width
n_points = 20  # number of points per edge (including endpoints)
edge = np.linspace(-w, w, num=n_points)
stream_points = np.concatenate([
    np.column_stack([edge, np.full_like(edge, w)]),     # top edge (y = +w)
    np.column_stack([edge, np.full_like(edge, -w)]),    # bottom edge (y = -w)
    np.column_stack([np.full_like(edge, -w), edge]),    # left edge (x = -w)
    np.column_stack([np.full_like(edge, w), edge])      # right edge (x = +w)
])
speed = np.sqrt(f1**2 + f2**2)
lw = 0.3 + 1.7 * speed / speed.max()

fig, ax = plt.subplots()
ax.axis('off'); ax.set_aspect('equal', 'box')
plt.streamplot(x1, x2, f1, f2, start_points=stream_points, density=10, color='#0085ff', linewidth=lw)

# Axes
# Arrow for x-axis
ax.annotate('',xy=(w,0),xytext=(-w,0),arrowprops=dict(arrowstyle='->', color='black', linewidth=1.2))
# Arrow for y-axis
ax.annotate('',xy=(0,w),xytext=(0,-w),arrowprops=dict(arrowstyle='->', color='black', linewidth=1.2))


fig.savefig('./hopf-stable-phasep.pdf', bbox_inches='tight')
plt.close()

# LDS check for W_LDS = W - I with trace(P) = 1
W_lds = W - np.eye(2)
p = cp.Variable(2, pos=True)
P = cp.diag(p)
M = W_lds.T @ P + P @ W_lds
constraints = [M << -1e-6 * np.eye(2), cp.sum(p) == 1]
prob = cp.Problem(cp.Minimize(0), constraints)
prob.solve()

print("Checking LDS for matrix -I + W with trace(P) = 1:")
if prob.status == cp.OPTIMAL:
    print("Matrix is Lyapunov diagonally stable.")
    print("Diagonal matrix P:\n", np.diag(p.value))
    
    # Energy landscape: V(x) = p1*ln(cosh(x1)) + p2*ln(cosh(x2))
    V = p.value[0] * np.log(np.cosh(x1)) + p.value[1] * np.log(np.cosh(x2))

    fig = plt.figure(figsize=(6, 6), dpi=300)
    ax = fig.add_subplot(111, projection='3d')
    ax.set_zlim(V.min() - 0.1, V.max())
    ax.plot_surface(x1, x2, V, cmap="bwr", lw=0, rstride=1, cstride=1, alpha=0.9)
    ax.contour(x1, x2, V, 30, cmap="gray", offset=V.min() - 0.1, linewidths=1)

    ax.set_xlabel(r'$x_1$'); ax.set_ylabel(r'$x_2$'); ax.set_zlabel(r'$V(x)$')
    ax.text(2, 0, V.min() + 3.5, r'$V_p(x)$', fontsize=15)
    fig.savefig('./hopf-stable-energy.pdf', bbox_inches='tight')
    plt.close()
else:
    print("Matrix is NOT Lyapunov diagonally stable")

    
