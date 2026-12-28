# Python script of the textbook "Lectures on Neural Dynamics",
# by Francesco Bullo, https://fbullo.github.io/lnd

# libraries
import numpy as np; import matplotlib.pyplot as plt; import math
plt.rcParams.update({"text.usetex": True, "font.family": "serif", "font.serif": ["Computer Modern Roman"] })

# define a grid
myrange = 2.25;   x2, x1 = np.mgrid[0:myrange:43j, 0:myrange:43j]

# define vector field on grid
u1= 1; u2=.8;
f1, f2 = np.mgrid[0:myrange:43j, 0:myrange:43j]
for i in range(43):
    for j in range(43):
        f1[i,j] = x1[i,j]*(u1 - (x1[i,j]**2 + x2[i,j]**2))
        f2[i,j] = x2[i,j]*(u2 - (x1[i,j]**2 + x2[i,j]**2))

# compute length of arrows
speed = np.sqrt(f1**2 + f2**2)
lw = .3 + 1.7*speed / speed.max()

# visualize phase portrait (streamplot)
fig, ax = plt.subplots(); ax.set_aspect('equal', 'box'); ax.axis('off')
plt.streamplot(x1,x2, f1,f2, density=2.5, color='#0085ff', linewidth=lw)
ax.axvline(x=0)
ax.axhline(y=0)

# save image
fig.savefig('./wta-phaseportrait.pdf', bbox_inches='tight'); plt.close()
