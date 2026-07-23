"""
Stress-testing contrastive dynamical-system identification (DYSCO / DYNCL style)
on four biological test systems.

Minimal, dependency-light: numpy + autograd only.

Core idea (DYNCL, Schneider et al. / DYSCO, Muratore et al.):
  latent z_t evolves under system dynamics; we observe noisy channels x_t = mix(z_t)+noise.
  A contrastive (InfoNCE) objective over temporally adjacent pairs, with a learned
  latent dynamics model, is proven to recover z_t up to an AFFINE transform -- IF the
  observation noise across channels is independent.

Stress axis (the assumption we break):
  a shared, temporally-autocorrelated environmental driver (AR(1)) contaminates BOTH
  channels. This is "correlated noise across observation channels" = shared environmental
  forcing, routinely present in biological data. rho scales its amplitude.

Recovery metric: after training, regress recovered latent onto TRUE latent (best affine
  fit) and report R^2. R^2 -> 1 means identifiable up to affine; drop = failure.
"""
import numpy as np
import autograd.numpy as anp
from autograd import grad

RNG = np.random.default_rng(0)

# ----------------------------------------------------------------------------
# 1. Test systems: return standardized latent trajectory z (T x d)
# ----------------------------------------------------------------------------
def sys_microbial(T, seed):
    """Logistic (Verhulst) microbial growth. Monotone, saturating, 1D."""
    r = np.random.default_rng(seed)
    x = 0.02 + 0.01 * r.random()
    K = 1.0
    rr = 0.12
    z = []
    for _ in range(T):
        z.append(x)
        x = x + rr * x * (1 - x / K)
    return np.array(z)[:, None]

def sys_lotka_volterra(T, seed):
    """Predator-prey oscillations, 2D."""
    r = np.random.default_rng(seed)
    a, b, c, d = 0.55, 0.028, 0.84, 0.026
    dt = 0.08
    prey = 30 + 5 * r.random()
    pred = 12 + 3 * r.random()
    Z = []
    for _ in range(T):
        Z.append([prey, pred])
        dprey = a * prey - b * prey * pred
        dpred = -c * pred + d * prey * pred
        prey = max(prey + dt * dprey, 1e-3)
        pred = max(pred + dt * dpred, 1e-3)
    return np.array(Z)

def sys_sir(T, seed):
    """SIR epidemic near threshold (R0 just above 1). Metastable. Latent (S,I), 2D."""
    r = np.random.default_rng(seed)
    N = 1.0
    beta, gamma = 0.32, 0.28          # R0 = beta/gamma ~ 1.14 (near threshold)
    S = 0.99
    I = 0.01 + 0.005 * r.random()
    Z = []
    for _ in range(T):
        Z.append([S, I])
        newinf = beta * S * I
        newrec = gamma * I
        S = max(S - newinf, 1e-6)
        I = max(I + newinf - newrec, 1e-8)
    return np.array(Z)

def sys_stock_recruit(T, seed):
    """Ricker stock-recruitment. Weak nonlinear signal, data-limited. Latent (S,R), 2D."""
    r = np.random.default_rng(seed)
    alpha, beta = 1.9, 0.9
    S = 0.6 + 0.2 * r.random()
    Z = []
    for _ in range(T):
        # recruitment with modest process noise (stock-recruit is famously noisy)
        R = alpha * S * np.exp(-beta * S) * np.exp(0.15 * r.standard_normal())
        Z.append([S, R])
        S = R  # recruits become next stock
    return np.array(Z)

SYSTEMS = {
    "Microbial growth\n(logistic)": (sys_microbial, 1),
    "Predator-prey\n(Lotka-Volterra)": (sys_lotka_volterra, 2),
    "Epidemic\n(SIR near threshold)": (sys_sir, 2),
    "Stock-recruitment\n(Ricker)": (sys_stock_recruit, 2),
}

def standardize(z):
    return (z - z.mean(0)) / (z.std(0) + 1e-8)

# ----------------------------------------------------------------------------
# 2. Observation model: two channels + shared AR(1) environmental forcing
# ----------------------------------------------------------------------------
def make_observations(z, rho, sigma, seed):
    """
    z: (T,d) standardized true latent.
    Two channels, each a random linear mixing of z, plus:
      - independent iid measurement noise (sigma)
      - a SHARED AR(1) environmental driver scaled by rho (correlated across channels)
    Returns X: (T, 2*d) observations.
    """
    r = np.random.default_rng(seed + 777)
    T, d = z.shape
    # shared temporally-autocorrelated environmental driver, loaded onto obs dims
    phi = 0.85
    e = np.zeros(T)
    for t in range(1, T):
        e[t] = phi * e[t - 1] + np.sqrt(1 - phi**2) * r.standard_normal()
    e = (e - e.mean()) / (e.std() + 1e-8)
    load = r.standard_normal((2 * d,))               # how the driver hits each obs dim
    chans = []
    for c in range(2):
        W = r.standard_normal((d, d))
        chans.append(z @ W.T)
    X = np.concatenate(chans, axis=1)                # (T, 2d)
    X = (X - X.mean(0)) / (X.std(0) + 1e-8)
    meas = sigma * r.standard_normal(X.shape)        # independent measurement noise
    shared = rho * np.outer(e, load)                 # shared forcing (correlated part)
    X = X + meas + shared
    return X

# ----------------------------------------------------------------------------
# 3. Minimal contrastive identifier (DYNCL-style InfoNCE)
# ----------------------------------------------------------------------------
def init_params(m, d, h, seed):
    r = np.random.default_rng(seed + 123)
    s = 0.3
    return {
        "eW1": s * r.standard_normal((m, h)), "eb1": np.zeros(h),
        "eW2": s * r.standard_normal((h, d)), "eb2": np.zeros(d),
        "fW1": s * r.standard_normal((d, h)), "fb1": np.zeros(h),
        "fW2": s * r.standard_normal((h, d)), "fb2": np.zeros(d),
    }

def encode(p, X):
    h1 = anp.tanh(X @ p["eW1"] + p["eb1"])
    return h1 @ p["eW2"] + p["eb2"]

def dynamics(p, Z):
    h1 = anp.tanh(Z @ p["fW1"] + p["fb1"])
    return Z + (h1 @ p["fW2"] + p["fb2"])   # residual predictor

def infonce_loss(p, Xa, Xb, tau=1.0):
    """Anchor x_t, positive x_{t+1}; negatives = all other next-states in batch."""
    za = encode(p, Xa)              # (B,d)
    zb = encode(p, Xb)              # (B,d)
    pred = dynamics(p, za)          # (B,d) predicted next latent
    # similarity = -||zb_j - pred_i||^2 / tau  -> (B,B)
    diff = pred[:, None, :] - zb[None, :, :]
    sim = -anp.sum(diff**2, axis=2) / tau
    logits = sim - anp.max(sim, axis=1, keepdims=True)
    logp = logits - anp.log(anp.sum(anp.exp(logits), axis=1, keepdims=True))
    B = Xa.shape[0]
    return -anp.mean(anp.diag(logp)) + 1e-4 * (
        anp.sum(p["eW2"]**2))  # tiny reg to keep latent scale bounded

def adam_train(p, Xa, Xb, steps=350, lr=0.02):
    g = grad(infonce_loss)
    m = {k: np.zeros_like(v) for k, v in p.items()}
    v = {k: np.zeros_like(v) for k, v in p.items()}
    b1, b2, eps = 0.9, 0.999, 1e-8
    for t in range(1, steps + 1):
        gr = g(p, Xa, Xb)
        for k in p:
            m[k] = b1 * m[k] + (1 - b1) * gr[k]
            v[k] = b2 * v[k] + (1 - b2) * gr[k]**2
            mh = m[k] / (1 - b1**t)
            vh = v[k] / (1 - b2**t)
            p[k] = p[k] - lr * mh / (np.sqrt(vh) + eps)
    return p

def affine_r2(z_hat, z_true):
    """Best affine map z_hat -> z_true; return R^2 (variance explained), averaged over dims."""
    A = np.concatenate([z_hat, np.ones((z_hat.shape[0], 1))], axis=1)
    coef, *_ = np.linalg.lstsq(A, z_true, rcond=None)
    pred = A @ coef
    ss_res = np.sum((z_true - pred)**2, axis=0)
    ss_tot = np.sum((z_true - z_true.mean(0))**2, axis=0) + 1e-12
    return float(np.mean(1 - ss_res / ss_tot))

def run_once(system_fn, d, T, rho, sigma, seed):
    z = standardize(system_fn(T, seed))
    X = make_observations(z, rho, sigma, seed)
    m = X.shape[1]
    Xa, Xb = X[:-1], X[1:]
    p = init_params(m, d, h=16, seed=seed)
    p = adam_train(p, Xa, Xb)
    z_hat = encode(p, X)
    z_hat = np.asarray(z_hat)
    return affine_r2(z_hat, z)

if __name__ == "__main__":
    # quick sanity check: rho=0 should give high R^2
    for name, (fn, d) in SYSTEMS.items():
        r2 = run_once(fn, d, T=500, rho=0.0, sigma=0.25, seed=1)
        print(f"[sanity rho=0] {name.splitlines()[0]:28s} R2={r2:.3f}")
