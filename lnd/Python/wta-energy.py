# Python script of the textbook "Lectures on Neural Dynamics",
# by Francesco Bullo, https://fbullo.github.io/lnd

# libraries
import numpy as np; import matplotlib.pyplot as plt; from matplotlib import cm

# 1-dimensional plot
def Ewta1(x1):
    return -1/2*(x1**2) + 1/4*(x1**4)

x1 = np.linspace(0, 1.3, 111); y1 = Ewta1(x1)
fig1, ax1 = plt.subplots(); ax1.plot(x1, y1)

# save files
fig1.savefig('./wta-energy-1d.pdf', bbox_inches='tight')


# 2 dimensional contour plot
u1=1; u2=.25; 
def Ewta(x1, x2, offset):
    return -1/2*(u1 * x1**2 + u2 * x2**2) + 1/4*(x1**2 + x2**2)**2 + offset

X1, X2 = np.mgrid[0:1.3:50j, 0:1.3:50j]
Z = Ewta(X1, X2,0)
fig = plt.figure(); ax = fig.add_subplot(111, projection="3d")
ax.plot_surface(X1, X2, Z, cmap="bwr", lw=0.5, rstride=1, cstride=1)
ax.contour(X1, X2, Z, 150, linewidths=1, cmap="gray", linestyles="solid", offset=0)

# save image
fig.savefig('./wta-energy-2d.pdf', bbox_inches='tight'); plt.close()

