import json
import numpy as np
import matplotlib.pyplot as plt
from matplotlib import font_manager

sw = json.load(open("sweep_results.json"))
ph = json.load(open("phase_results.json"))

plt.rcParams.update({
    "font.family": "DejaVu Sans", "font.size": 11,
    "axes.spines.top": False, "axes.spines.right": False,
    "axes.grid": True, "grid.alpha": 0.25, "grid.linewidth": 0.6,
})

fig = plt.figure(figsize=(12.4, 5.4))
gs = fig.add_gridspec(1, 2, width_ratios=[1.15, 1.0], wspace=0.28)

# ---- Panel A: recovery vs cross-channel noise correlation --------------------
axA = fig.add_subplot(gs[0, 0])
colors = {
    "Microbial growth\n(logistic)": "#2a9d8f",
    "Predator-prey\n(Lotka-Volterra)": "#e76f51",
    "Epidemic\n(SIR near threshold)": "#457b9d",
    "Stock-recruitment\n(Ricker)": "#9d4edd",
}
markers = {"Microbial growth\n(logistic)": "o", "Predator-prey\n(Lotka-Volterra)": "s",
           "Epidemic\n(SIR near threshold)": "^", "Stock-recruitment\n(Ricker)": "D"}
for name, rows in sw["A"].items():
    x = [r[0] for r in rows]; m = np.array([r[1] for r in rows]); sd = np.array([r[2] for r in rows])
    c = colors[name]
    axA.plot(x, m, marker=markers[name], color=c, lw=2.2, ms=6,
             label=name.replace("\n", " "))
    axA.fill_between(x, m - sd, m + sd, color=c, alpha=0.13, lw=0)
axA.axhspan(0.9, 1.0, color="#dfeee6", alpha=0.5, zorder=0)
axA.text(1.3, 0.905, "scientifically\nactionable (R²≥0.9)", ha="right", va="bottom",
         fontsize=8.5, color="#2a7", style="italic")
axA.set_xlabel("Cross-channel noise correlation  ρ\n(shared environmental forcing →)")
axA.set_ylabel("Latent recovery  R²  (affine-aligned)")
axA.set_title("A.  The core assumption, stress-tested", fontweight="bold", loc="left")
axA.set_ylim(0.45, 1.02); axA.set_xlim(-0.03, 1.33)
axA.legend(frameon=False, fontsize=9, loc="lower left", ncol=1, handlelength=1.6)

# ---- Panel B: microbial identifiability phase diagram ------------------------
axB = fig.add_subplot(gs[0, 1])
grid = np.array(ph["grid"]); rhos = ph["rhos"]; sigs = ph["sigs"]
im = axB.imshow(grid, origin="lower", aspect="auto", cmap="RdYlGn",
                vmin=0.45, vmax=1.0,
                extent=[min(rhos), max(rhos), 0, len(sigs)])
# y ticks at row centers
axB.set_yticks(np.arange(len(sigs)) + 0.5); axB.set_yticklabels(sigs)
axB.set_xticks(rhos)
for i in range(len(sigs)):
    for j in range(len(rhos)):
        axB.text(rhos[j], i + 0.5, f"{grid[i, j]:.2f}", ha="center", va="center",
                 fontsize=8, color="black", alpha=0.75)
# actionable contour at R2 = 0.9
X = np.array(rhos); Y = np.arange(len(sigs)) + 0.5
cs = axB.contour(X, Y, grid, levels=[0.9], colors="black", linewidths=1.8, linestyles="--")
axB.set_xlabel("Cross-channel noise correlation  ρ")
axB.set_ylabel("Measurement noise  σ")
axB.set_title("B.  Microbial phase diagram of identifiability", fontweight="bold", loc="left")
cb = fig.colorbar(im, ax=axB, fraction=0.046, pad=0.03)
cb.set_label("recovery R²")
axB.plot([], [], "k--", lw=1.8, label="R²=0.9 actionable boundary")
axB.legend(frameon=False, fontsize=8.5, loc="lower left")

fig.suptitle("Does contrastive system identification (DYSCO/DYNCL) survive real biological data?",
             fontsize=13.5, fontweight="bold", y=1.005)
fig.text(0.5, -0.11,
         "Minimal DYNCL-style identifier (MLP encoder + learned dynamics, InfoNCE), tested on 4 dynamical regimes. "
         "Two noisy observation channels share an AR(1) environmental driver whose amplitude ρ breaks the "
         "framework's cross-channel independence assumption. Bands = ±1 SD over seeds.",
         ha="center", fontsize=8.3, color="#444", wrap=True)

fig.savefig("dysco_stresstest_figure.png", dpi=200, bbox_inches="tight", facecolor="white")
print("saved dysco_stresstest_figure.png")
