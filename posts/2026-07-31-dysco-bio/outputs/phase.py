import json, os, time, numpy as np
from dysco_stresstest import SYSTEMS, run_once

fn, d = SYSTEMS["Microbial growth\n(logistic)"]
RHOS = [0.0, 0.25, 0.5, 0.75, 1.0, 1.3]          # cross-channel correlation
SIGS = [0.05, 0.15, 0.3, 0.5, 0.8]               # measurement noise
SEEDS = [1, 2]
CKPT = "phase_ckpt.json"
BUDGET = 38.0

jobs = [(r, s, sd) for r in RHOS for s in SIGS for sd in SEEDS]
done = json.load(open(CKPT)) if os.path.exists(CKPT) else {}
k = lambda j: f"{j[0]}|{j[1]}|{j[2]}"

t0, ran = time.time(), 0
for j in jobs:
    if k(j) in done: continue
    r, s, sd = j
    done[k(j)] = run_once(fn, d, T=400, rho=r, sigma=s, seed=sd)
    ran += 1
    json.dump(done, open(CKPT, "w"))
    if time.time() - t0 > BUDGET: break

remaining = sum(1 for j in jobs if k(j) not in done)
print(f"ran={ran} done={len(done)}/{len(jobs)} remaining={remaining}")
if remaining == 0:
    grid = [[float(np.mean([done[f"{r}|{s}|{sd}"] for sd in SEEDS])) for r in RHOS] for s in SIGS]
    json.dump({"grid": grid, "rhos": RHOS, "sigs": SIGS}, open("phase_results.json", "w"), indent=2)
    print("FINISHED")
