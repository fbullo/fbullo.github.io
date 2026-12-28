# Python script of the textbook "Lectures on Neural Dynamics",
# by Francesco Bullo, https://fbullo.github.io/lnd

# libraries
import numpy as np; import matplotlib.pyplot as plt; import math 

# grid and vector field
w = 4; x2, x1 = np.mgrid[-w:w:40j, -w:w:40j]
a11 = 5; a12 = .9; a21 = -.9; a22 = 5;
bias1 = 0; bias2 = 0;
f1, f2 = np.mgrid[-5:5:40j, -5:5:40j]
for i in range(40):
    for j in range(40):
        f1[i,j] = -x1[i,j] + math.tanh(a11 * x1[i,j] + a12 * x2[i,j] + bias1)
        f2[i,j] = -x2[i,j] + math.tanh(a21 * x1[i,j] + a22 * x2[i,j] + bias2)

# visualization: length of arrows
speed = np.sqrt(f1**2 + f2**2); lw = .3 + 1.7*speed / speed.max()

# visualization: stream points
tmp1 = list(zip(np.arange(-w,w,.2), np.linspace(w,w, int(2*w/.2) )))
tmp2 = list(zip(np.arange(-w,w,.2), np.linspace(-w,-w, int(2*w/.2) ) ))
tmp3 = list(zip(np.linspace(-w,-w, int(2*w/.2)), np.arange(-w,w,.2)  ))
tmp4 = list(zip(np.linspace(w,w, int(2*w/.2)), np.arange(-w,w,.2)  ))
tmp5 = list(zip(np.arange(-w,w,.2), np.linspace(0.1,0.1, int(2*w/.2) )))
tmp6 = list(zip(np.arange(-w,w,.2), np.linspace(-0.1,-0.1, int(2*w/.2) )))
tmp7 = list(zip(np.linspace(-0.1,-0.1, int(2*w/.2)), np.arange(-w,w,.2)  ))
tmp8 = list(zip(np.linspace(.1,.1, int(2*w/.2)), np.arange(-w,w,.2)  ))
stream_points = np.array(tmp1+tmp2+tmp3+tmp4+tmp5+tmp6+tmp7+tmp8)

fig, ax = plt.subplots(); ax.set_aspect('equal', 'box'); ax.axis('off')
## plt.streamplot(x1,x2, f1,f2, start_points=stream_points, density=10, color='#0085ff', linewidth=lw)
plt.streamplot(x1,x2, f1,f2, density=2.5, color='#0085ff', linewidth=lw)
ax.axvline(x=0); ax.axhline(y=0)

# save image
fig.savefig('fr-phaseport-ms.pdf', bbox_inches='tight'); plt.close()
