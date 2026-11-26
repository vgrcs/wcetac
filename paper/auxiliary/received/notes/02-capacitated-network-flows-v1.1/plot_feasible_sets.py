"""Regenerate the illustrative vector figure (Python + Matplotlib)."""
from pathlib import Path
import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
import numpy as np

root = Path(__file__).resolve().parent
(root / "figures").mkdir(exist_ok=True)
plt.rcParams.update({
    "font.family": "serif", "mathtext.fontset": "cm", "font.size": 10,
    "axes.labelsize": 11, "axes.titlesize": 10, "pdf.fonttype": 42,
})
blue, orange, gray = "#214e68", "#bd6327", "#a7aeb3"
fig, axs = plt.subplots(1, 2, figsize=(6.35, 3.0), layout="constrained")
for ax in axs:
    ax.set_xlim(-.06, 1.08)
    ax.set_ylim(-.06, 1.08)
    ax.set_aspect("equal")
    ax.set_xticks([0, .5, 1], ["0", r"$\frac{1}{2}$", "1"])
    ax.set_yticks([0, .5, 1], ["0", r"$\frac{1}{2}$", "1"])
    ax.set_xlabel(r"$x_1$")
    ax.set_ylabel(r"$x_2$", rotation=0, labelpad=10)
    ax.spines[["top", "right"]].set_visible(False)
    ax.spines[["left", "bottom"]].set_color(gray)
    ax.tick_params(length=3, color=gray)
    ax.grid(alpha=.12)

t = np.linspace(0, 1, 100)
axs[0].plot(t, 1-t, lw=2.5, color=blue)
axs[0].scatter([0, 1], [1, 0], s=42, c=blue, zorder=3)
axs[0].scatter([.5], [.5], s=42, c=orange, zorder=3)
axs[0].annotate("fractional optimum", xy=(.5, .5), xytext=(.26, .76),
                fontsize=9, arrowprops={"arrowstyle":"-", "color":orange})
axs[0].text(.14, .20, r"All points: $c^{\mathsf{T}}x=1$", fontsize=9)
axs[0].set_title(r"Integer capacities; $c=(1,1)$", pad=12)

axs[1].plot(t[t>=.5], 1-t[t>=.5], lw=1.6, color=gray, ls="--")
t = np.linspace(0, .5, 60)
axs[1].plot(t, 1-t, lw=2.5, color=blue)
axs[1].scatter([0], [1], s=42, c=blue, zorder=3)
axs[1].scatter([.5], [.5], s=42, c=orange, zorder=3)
axs[1].annotate(r"LP optimum: $\frac{1}{2}$", xy=(.5, .5), xytext=(.51, .80),
                fontsize=9, arrowprops={"arrowstyle":"-", "color":orange})
axs[1].annotate("integer optimum: 0", xy=(0, 1), xytext=(.06, .18),
                fontsize=9, arrowprops={"arrowstyle":"-", "color":blue,
                                       "connectionstyle":"angle,angleA=180,angleB=-90,rad=8"})
axs[1].set_title(r"Fractional capacity; $c=(1,0)$", pad=12)
fig.savefig(root / "figures/feasible-sets.pdf", metadata={"Title":"Feasible sets and optimal points"})
fig.savefig(root / "figures/feasible-sets.png", dpi=180)
print(root / "figures/feasible-sets.pdf")
