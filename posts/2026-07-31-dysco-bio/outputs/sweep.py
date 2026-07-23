import json, os, time, numpy as np
from dysco_stresstest import SYSTEMS, run_once

SEEDS = [1, 2, 3]
RHOS = [0.0, 0.2, 0.4, 0.6, 0.8, 1.0, 1.3]     # cross-channel noise correlation
LENS = [40, 80, 160, 320, 640]                  # time-series length
CKPT = "sweep_ckpt.json"
BUDGET = 38.0                                    # seconds per invocation

# build job list: (panel, sysname, x, seed)
jobs = []
for name in SYSTEMS:
    for rho in RHOS:
        for s in SEEDS:
            jobs.append(("A", name, rho, s))
    for T in LENS:
        for s in SEEDS:
            jobs.append(("B", name, T, s))

done = {}
if os.path.exists(CKPT):
    done = json.load(open(CKPT))

def key(j):
    return f"{j[0]}|{j[1]}|{j[2]}|{j[3]}"

t0 = time.time()
ran = 0
for j in jobs:
    if key(j) in done:
        continue
    panel, name, x, s = j
    fn, d = SYSTEMS[name]
    if panel == "A":
        r2 = run_once(fn, d, T=500, rho=x, sigma=0.2, seed=s)
    else:
        r2 = run_once(fn, d, T=int(x), rho=0.5, sigma=0.2, seed=s)
    done[key(j)] = r2
    ran += 1
    json.dump(done, open(CKPT, "w"))
    if time.time() - t0 > BUDGET:
        break

remaining = sum(1 for j in jobs if key(j) not in done)
print(f"ran={ran} done={len(done)}/{len(jobs)} remaining={remaining}")

if remaining == 0:
    # aggregate
    A = {name: [] for name in SYSTEMS}
    B = {name: [] for name in SYSTEMS}
    for name in SYSTEMS:
        for rho in RHOS:
            v = [done[f"A|{name}|{rho}|{s}"] for s in SEEDS]
            A[name].append((rho, float(np.mean(v)), float(np.std(v))))
        for T in LENS:
            v = [done[f"B|{name}|{T}|{s}"] for s in SEEDS]
            B[name].append((T, float(np.mean(v)), float(np.std(v))))
    json.dump({"A": A, "B": B, "rhos": RHOS, "lens": LENS},
              open("sweep_results.json", "w"), indent=2)
    print("FINISHED")
