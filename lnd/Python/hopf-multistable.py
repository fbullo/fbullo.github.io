# Python script of the textbook "Lectures on Neural Dynamics",
# by Francesco Bullo, https://fbullo.github.io/lnd

# libraries
import numpy as np; import matplotlib.pyplot as plt; from math import tanh
plt.rcParams.update({"text.usetex": True,"font.family": "serif","font.serif": ["Computer Modern Roman"]})

# ------------------ System Parameters ------------------

A = np.array([[1.5, 0.1], [0.1, 1.5]]); ubias = np.array([0, 0])
a11, a12 = A[0]; a21, a22 = A[1]; bias1, bias2 = ubias

# ------------------ PHASE PORTRAIT ------------------

w = 4; x2, x1 = np.mgrid[-w:w:40j, -w:w:40j]

# vectorized computation of the vector field
f1 = -x1 + a11 * np.tanh(x1) + a12 * np.tanh(x2) + bias1
f2 = -x2 + a21 * np.tanh(x1) + a22 * np.tanh(x2) + bias2

# stream points and line width
tmp1 = list(zip(np.arange(-w,w,.4), np.linspace(w,w, int(2*w/.4) )))
tmp2 = list(zip(np.arange(-w,w,.4), np.linspace(-w,-w, int(2*w/.4) ) ))
tmp3 = list(zip(np.linspace(-w,-w, int(2*w/.4)), np.arange(-w,w,.4)  ))
tmp4 = list(zip(np.linspace(w,w, int(2*w/.4)), np.arange(-w,w,.4)  ))
stream_points = np.array(tmp1+tmp2+tmp3+tmp4)
speed = np.sqrt(f1**2 + f2**2); lw = .3 + 1.7*speed / speed.max()

# streamplot
fig, ax = plt.subplots(figsize=(6, 6), dpi=300); ax.set_aspect('equal', 'box'); ax.axis('off')
plt.streamplot(x1,x2, f1,f2, density=3, color='#0085ff', linewidth=lw)
# Axes
# Arrow for x-axis
ax.annotate('',xy=(w,0),xytext=(-w,0),arrowprops=dict(arrowstyle='->', color='black', linewidth=1.2))
# Arrow for y-axis
ax.annotate('',xy=(0,w),xytext=(0,-w),arrowprops=dict(arrowstyle='->', color='black', linewidth=1.2))
fig.savefig('./hopf-multistable-phasep.pdf', bbox_inches='tight'); plt.close()

# ------------------ ENERGY LANDSCAPE ------------------

myrange = 4; x1 = np.linspace(-myrange, myrange, 100); x2 = np.linspace(-myrange, myrange, 100)
X1, X2 = np.meshgrid(x1, x2)

# Vectorized energy computation
T1 = np.tanh(X1); T2 = np.tanh(X2)
T = np.stack([T1, T2], axis=-1)  # shape (100,100,2)
X = np.stack([X1, X2], axis=-1)

# Energy function
quad_term = np.einsum('...i,ij,...j->...', T, A, T)
dot_term = np.sum(X * T, axis=-1)
entropy_term = np.log(np.cosh(X1)) + np.log(np.cosh(X2))
Z = -0.5 * quad_term + dot_term - entropy_term

# Plot energy landscape
fig = plt.figure(figsize=(6, 6), dpi=300); ax = fig.add_subplot(111, projection='3d')
myoffset = -0.7; ax.set_zlim(myoffset, 0)
ax.plot_surface(X1, X2, Z, cmap="bwr", lw=0, rstride=1, cstride=1)
ax.contour(X1, X2, Z, 30, linewidths=1, cmap="gray", linestyles="solid", offset=myoffset)
ax.set_xlabel(r'$x_1$'); ax.set_ylabel(r'$x_2$');
ax.text(x=3, y=0, z=Z.min()-myoffset-.1, s=r'$\mathcal{E}_{\textsf{H}}(x_1,x_2)$', fontsize=15)
fig.savefig('./hopf-multistable-energy.pdf', bbox_inches='tight'); plt.close()

