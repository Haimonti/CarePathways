"""ExGAN for inpatient admissions: generate realistic prolonged stays.

Follows Bhatia, Jain & Hooi, "ExGAN: Adversarial Generation of Extreme
Samples", AAAI 2021 (arXiv:2009.08454), and their code at
github.com/Stream-AD/ExGAN (commit a67d5ea). Their samples are 64x64 rainfall
maps and extremeness is total rainfall. Here a sample is one admission (its
feature vector plus length of stay) and extremeness is the length of stay.

Usage:
    python exgan.py <sequences.pkl> <assignments.csv> <out_dir> [--stage all|dcgan|shift|evt|train|sample]

Stages, each saving to out_dir and reusing earlier results if present:
    dcgan   plain GAN on all training admissions            (repo: DCGAN.py)
    shift   distribution shifting, c=0.75, k=10              (paper Alg. 1; DistributionShifting.py)
    evt     GPD fit to the longest real stays                (paper Sec. 3.1; EVT Analysis.ipynb)
    train   conditional GAN with the extremeness loss        (paper Alg. 2, Eq. 2; ExGAN.py)
    sample  synthetic prolonged stays + quality checks       (paper Eq. 3-4; ExGANSampling.py)

Only training admissions are used. Differences from the repo:
- Linear layers instead of convolutions (an admission is a vector, not an image),
  LayerNorm in place of InstanceNorm.
- Training length matched on number of updates, not epochs (12,689 admissions vs
  2,557 maps): 200 epochs for dcgan and train, 20 per shifting stage.
- BCE written out by hand: the repo's smoothed labels go up to 1.2, which
  PyTorch 1.5 accepted and current nn.BCELoss rejects.
- DCGAN.py and DistributionShifting.py take the batch size from
  images[0].shape[0], i.e. the channel count, so they make one fake sample per
  update. Full batches are used here, as ExGAN.py does.
- The shifted dataset is kept at exactly n samples (paper Alg. 1); the repo's
  slicing makes it slightly larger.
- GPD is fitted to real stays, as in the repo notebook; the paper's Alg. 2
  fits it to the shifted data.
"""
import argparse
import csv
import json
import os
import pickle
import time
from copy import deepcopy
from pathlib import Path

import numpy as np
import pandas as pd
import torch
import torch.nn as nn
from scipy.stats import genpareto

GROUPS = ["reason=", "enc_code=", "GENDER=", "RACE=", "ETHNICITY=", "MARITAL="]
LOS_MIN, LOS_MAX = 1, 500
LATENT = 20
C, K = 0.75, 10


class Codec:
    """Admission (features + LOS) <-> vector in [-1, 1].

    Columns are min/max scaled on training data; the last value is log(1+LOS),
    so E(x) = LOS is differentiable, which the extremeness loss needs.
    Decoding: argmax within each one-hot group, sign for code flags, LOS
    rounded to whole days in [1, 500].
    """
    def __init__(self, X, names):
        d = X.shape[1]
        self.groups = [g for g in ([j for j, n in enumerate(names) if n.startswith(p)] for p in GROUPS) if g]
        grouped = {j for g in self.groups for j in g}
        is01 = [set(np.unique(X[:, j])) <= {0.0, 1.0} for j in range(d)]
        self.binary = [j for j in range(d) if j not in grouped and is01[j]]
        self.numeric = [j for j in range(d) if j not in grouped and not is01[j]]
        self.lo = X.min(0).astype(np.float64)
        span = X.max(0) - self.lo; span[span == 0] = 1.0; self.span = span
        self.ylo, self.yhi = np.log1p(LOS_MIN), np.log1p(LOS_MAX)
        self.dim = d + 1

    def encode(self, X, los):
        z = (np.log1p(los) - self.ylo) / (self.yhi - self.ylo) * 2 - 1
        return np.hstack([(X - self.lo) / self.span * 2 - 1, z[:, None]]).astype(np.float32)

    def los(self, Z):
        return torch.expm1((Z[:, -1] + 1) / 2 * (self.yhi - self.ylo) + self.ylo)

    def decode(self, Z):
        Z = np.asarray(Z, dtype=np.float64)
        X = (np.clip(Z[:, :-1], -1, 1) + 1) / 2 * self.span + self.lo
        X[:, self.binary] = Z[:, self.binary] > 0
        for g in self.groups:
            hot = np.zeros((len(Z), len(g))); hot[np.arange(len(Z)), Z[:, g].argmax(1)] = 1
            X[:, g] = hot
        los = np.expm1((np.clip(Z[:, -1], -1, 1) + 1) / 2 * (self.yhi - self.ylo) + self.ylo)
        return X.astype(np.float32), np.clip(np.rint(los), LOS_MIN, LOS_MAX).astype(np.int64)


def block(i, o):
    return nn.Sequential(nn.Linear(i, o), nn.LayerNorm(o), nn.LeakyReLU(0.2, True))


class Generator(nn.Module):
    def __init__(self, dim, conditional=False):
        super().__init__()
        self.conditional = conditional
        self.net = nn.Sequential(block(LATENT + conditional, 256), block(256, 512), block(512, 1024), nn.Linear(1024, dim))

    def forward(self, z, code=None):
        if self.conditional:
            z = torch.cat([z, code.view(-1, 1)], 1)
        return torch.tanh(self.net(z))


class Discriminator(nn.Module):
    # conditional: |e - E(x)| / e goes in next to the last hidden layer, as in ExGAN.py
    def __init__(self, dim, codec=None, conditional=False):
        super().__init__()
        self.codec, self.conditional = codec, conditional
        self.body = nn.Sequential(block(dim, 512), block(512, 256), block(256, 64))
        self.source = nn.Linear(64 + conditional, 1)

    def forward(self, x, e=None):
        h = self.body(x)
        if self.conditional:
            e = e.view(-1, 1)
            h = torch.cat([h, (e - self.codec.los(x).view(-1, 1)).abs() / e.abs()], 1)
        return torch.sigmoid(self.source(h))


def init(m):
    if isinstance(m, nn.Linear):
        nn.init.normal_(m.weight, 0.0, 0.02)


def labels(b):
    # smoothed labels with 5% flipped, as in all three repo scripts
    t = 0.7 + 0.5 * torch.rand(b); f = 0.3 * torch.rand(b)
    flip = (torch.rand(b) < 0.05).float()
    return (flip * f + (1 - flip) * t).view(-1, 1), (flip * t + (1 - flip) * f).view(-1, 1)


def bce(p, t):
    return -(t * torch.log(p).clamp(min=-100) + (1 - t) * torch.log(1 - p).clamp(min=-100)).mean()


def adam(m, lr):
    return torch.optim.Adam(m.parameters(), lr=lr, betas=(0.5, 0.999))


def step(opt, loss, model):
    opt.zero_grad(); loss.backward(); nn.utils.clip_grad_norm_(model.parameters(), 20); opt.step()


def train_gan(G, D, data, epochs, lrG, lrD, constant_target=False, noise=0.0, seed=0, log_every=0):
    gen = torch.Generator().manual_seed(seed)
    oG, oD = adam(G, lrG), adam(D, lrD)
    n = len(data)
    for ep in range(epochs):
        perm = torch.randperm(n, generator=gen)
        for s in range(0, n, 256):
            real = data[perm[s:s + 256]]; b = len(real); t, f = labels(b)
            sd = noise * max(1 - ep / max(epochs / 2, 1), 0)    # tiny input noise in DCGAN.py, fading out
            fake = G(torch.randn(b, LATENT))
            step(oD, bce(D(real + sd * torch.randn_like(real)), t) + bce(D(fake.detach()), f), D)
            step(oG, bce(D(fake), 0.9 * torch.ones(b, 1) if constant_target else t), G)
        if log_every and (ep + 1) % log_every == 0:
            print(f"  epoch {ep + 1}/{epochs}", flush=True)


@torch.no_grad()
def generate(G, n, code=None):
    G.eval()
    out = torch.cat([G(torch.randn(min(4096, n - s), LATENT), None if code is None else code[s:s + 4096])
                     for s in range(0, n, 4096)])
    G.train()
    return out


def most_extreme(codec, Z):
    return Z[torch.argsort(codec.los(Z), descending=True)]


def shift(G, D, codec, real_sorted, epochs, seed=0):
    """Paper Algorithm 1. Iteration i keeps the top floor(c^i n) real stays and
    fills up to n with the longest generated ones, then fine-tunes the GAN."""
    n = len(real_sorted)
    fake = most_extreme(codec, generate(G, int(n / C)))
    for i in range(1, K):
        keep = int(n * C ** i)
        t0 = time.time()
        train_gan(G, D, torch.cat([real_sorted[:keep], fake[:n - keep]]), epochs, 2e-5, 1e-5, seed=seed + i)
        nxt = int(n * C ** (i + 1))
        fake = most_extreme(codec, generate(G, int((n - nxt) / C) + 1))
        print(f"  stage {i}: {keep} real kept (LOS >= {codec.los(real_sorted[:keep]).min():.0f} d), "
              f"generated median LOS {codec.los(fake[:n - nxt]).median():.1f} d, {time.time() - t0:.0f}s", flush=True)
    keep = int(n * C ** K)
    shifted = torch.cat([real_sorted[:keep], fake[:n - keep]])
    return shifted[torch.randperm(n, generator=torch.Generator().manual_seed(seed))], keep


def fit_gpd(los):
    u = float(np.percentile(los, 100 * (1 - C ** K)))
    xi, _, sigma = genpareto.fit(los[los > u] - u, floc=0)
    return dict(u=u, xi=float(xi), sigma=float(sigma), n_exceed=int((los > u).sum()))


def gpd_tools(g):
    rv = genpareto(g["xi"], 0, g["sigma"])

    def sample_code(size):          # ExGAN.py: p ~ U(0, 0.95), e = G^-1(p) + u
        return torch.tensor(rv.ppf(np.random.rand(size) * 0.95) + g["u"], dtype=torch.float32)

    def code_for_tau(tau):          # paper Eq. 3: tau' = tau / c^k
        return float(rv.ppf(1 - tau / C ** K) + g["u"])

    return rv, sample_code, code_for_tau


def train_exgan(G, D, codec, shifted, sample_code, epochs, seed=0, log_every=20):
    """Paper Algorithm 2. Generator loss = adversarial + mean |E(G(z,e)) - e| / e."""
    gen = torch.Generator().manual_seed(seed); np.random.seed(seed); torch.manual_seed(seed)
    oG, oD = adam(G, 2e-4), adam(D, 1e-4)
    n = len(shifted); hist = []
    for ep in range(epochs):
        perm = torch.randperm(n, generator=gen)
        for s in range(0, n, 256):
            real = shifted[perm[s:s + 256]]; b = len(real); t, f = labels(b)
            code = sample_code(b)
            fake = G(torch.randn(b, LATENT), code)
            step(oD, bce(D(real, codec.los(real)), t) + bce(D(fake.detach(), code), f), D)
            l_ext = ((codec.los(fake) - code) / code).abs().mean()
            step(oG, bce(D(fake, code), t) + l_ext, G)
        hist.append(dict(epoch=ep + 1, L_ext=l_ext.item()))
        if log_every and (ep + 1) % log_every == 0:
            print(f"  epoch {ep + 1}/{epochs}: L_ext {l_ext.item():.3f}", flush=True)
    return hist


def load_train(seq_file, man_file, names):
    with open(seq_file, "rb") as f:
        seqs = pickle.load(f)
    with open(man_file, newline="") as f:
        split = {r["hadm_id"]: r["split"] for r in csv.DictReader(f)}
    X, y = [], []
    for s in seqs.values():
        for x, yv, h in zip(s["X"], s["Y"], s["hadm_ids"]):
            if split[str(h)] == "train":
                X.append(x); y.append(yv)
    X, y = np.asarray(X, np.float32), np.asarray(y, float)
    return X, y, Codec(X, names)


def checks(G, codec, code_for_tau, sample_code, X, y, thr, out, n_want):
    from sklearn.ensemble import HistGradientBoostingClassifier
    from sklearn.metrics import roc_auc_score
    from sklearn.model_selection import cross_val_predict

    rows = []
    for tau in [0.05, 0.02, 0.01, 0.005]:          # paper Eq. 4
        e = code_for_tau(tau)
        _, l = codec.decode(generate(G, 1000, torch.full((1000,), e)).numpy())
        rows.append(dict(tau=tau, requested_los=round(e, 1), median_generated=float(np.median(l)),
                         mape=float(np.mean(np.abs(l - e) / e))))
    print(pd.DataFrame(rows).round(3).to_string(index=False))

    np.random.seed(1); torch.manual_seed(1)
    Xs, ys, made = [], [], 0
    while sum(map(len, ys)) < n_want and made < 400_000:
        xb, lb = codec.decode(generate(G, 4096, sample_code(4096)).numpy()); made += 4096
        Xs.append(xb[lb > thr]); ys.append(lb[lb > thr])
    syn_X, syn_y = np.vstack(Xs)[:n_want], np.concatenate(ys)[:n_want]
    if not len(syn_y):
        raise RuntimeError("no generated stay above the cutoff; check training")
    np.savez_compressed(out / "synthetic_long_stays.npz", X=syn_X, los=syn_y)
    print(f"kept {len(syn_y)} prolonged stays out of {made} generated")

    real = X[y > thr]
    q = [10, 25, 50, 75, 90, 99]
    print("LOS percentiles", q, "real:", np.percentile(y[y > thr], q).round(1).tolist(),
          "synthetic:", np.percentile(syn_y, q).round(1).tolist())
    k = len(real); Xc = np.vstack([real, syn_X[:k]]); yc = np.r_[np.zeros(k), np.ones(k)]
    pc = cross_val_predict(HistGradientBoostingClassifier(random_state=0), Xc, yc, cv=5, method="predict_proba")[:, 1]
    flags = codec.binary + [j for g in codec.groups for j in g]
    corr = np.corrcoef(real[:, flags].mean(0), syn_X[:, flags].mean(0))[0, 1]
    A = torch.tensor(codec.encode(syn_X, np.ones(len(syn_X)))[:, :-1]); B = torch.tensor(codec.encode(X, np.ones(len(X)))[:, :-1])
    dcr = torch.cat([torch.cdist(A[s:s + 1024], B, p=1).min(1).values for s in range(0, len(A), 1024)]).numpy()
    summary = dict(conditioning=rows, real_vs_synthetic_auroc=float(roc_auc_score(yc, pc)), prevalence_corr=float(corr),
                   median_distance_to_closest_real=float(np.median(dcr)), exact_copies=int((dcr < 1e-6).sum()))
    print(json.dumps({k_: v for k_, v in summary.items() if k_ != "conditioning"}, indent=2))
    (out / "checks.json").write_text(json.dumps(summary, indent=2))


def main():
    p = argparse.ArgumentParser()
    p.add_argument("sequences"); p.add_argument("manifest"); p.add_argument("out")
    p.add_argument("--stage", choices=["all", "dcgan", "shift", "evt", "train", "sample"], default="all")
    p.add_argument("--spec", help="feature_spec.json (default: next to sequences)")
    p.add_argument("--dcgan_epochs", type=int, default=200)
    p.add_argument("--shift_epochs", type=int, default=20)
    p.add_argument("--exgan_epochs", type=int, default=200)
    p.add_argument("--n_synthetic", type=float, default=3.0, help="multiple of the real prolonged training stays")
    a = p.parse_args()
    out = Path(a.out); out.mkdir(parents=True, exist_ok=True)
    torch.set_num_threads(os.cpu_count())
    spec = Path(a.spec) if a.spec else Path(a.sequences).with_name("feature_spec.json")
    names = json.loads(spec.read_text())["feature_names"]

    X, y, codec = load_train(a.sequences, a.manifest, names)
    thr = float(y.mean() + 2 * y.std(ddof=0))
    Z = torch.tensor(codec.encode(X, y)); real_sorted = most_extreme(codec, Z)
    print(f"{len(y)} training admissions, {int((y > thr).sum())} prolonged (> {thr:.2f} d)")
    run = lambda s: a.stage in ("all", s)

    torch.manual_seed(0); np.random.seed(0)
    G, D = Generator(codec.dim), Discriminator(codec.dim)
    G.apply(init); D.apply(init)
    if (out / "dcgan.pt").exists():
        st = torch.load(out / "dcgan.pt"); G.load_state_dict(st["G"]); D.load_state_dict(st["D"])
    elif run("dcgan"):
        train_gan(G, D, Z, a.dcgan_epochs, 2e-4, 1e-4, constant_target=True, noise=1e-5, log_every=20)
        torch.save(dict(G=G.state_dict(), D=D.state_dict()), out / "dcgan.pt")
    l = codec.los(generate(G, 20000)).numpy()
    print(f"plain GAN: {(l > thr).mean():.2%} of samples above {thr:.1f} d (real data: {(y > thr).mean():.2%})")

    if (out / "shifted.pt").exists():
        shifted = torch.load(out / "shifted.pt")["shifted"]
    elif run("shift"):
        shifted, keep = shift(deepcopy(G), deepcopy(D), codec, real_sorted, a.shift_epochs)
        torch.save(dict(shifted=shifted, n_real=keep), out / "shifted.pt")

    g = fit_gpd(y)
    (out / "gpd_fit.json").write_text(json.dumps(g, indent=2))
    rv, sample_code, code_for_tau = gpd_tools(g)
    if run("evt"):
        print(f"GPD: u = {g['u']:.1f} d, xi = {g['xi']:.3f}, sigma = {g['sigma']:.3f}, {g['n_exceed']} exceedances")
        for x in [g["u"] + d for d in (2, 5, 10, 20, 40)]:
            print(f"  P(LOS > {x:.0f} | LOS > u): data {np.mean(y[y > g['u']] > x):.3f}, GPD {rv.sf(x - g['u']):.3f}")

    torch.manual_seed(0)
    Gx, Dx = Generator(codec.dim, True), Discriminator(codec.dim, codec, True)
    Gx.apply(init); Dx.apply(init)
    if (out / "exgan.pt").exists():
        st = torch.load(out / "exgan.pt"); Gx.load_state_dict(st["G"]); Dx.load_state_dict(st["D"])
    elif run("train"):
        hist = train_exgan(Gx, Dx, codec, shifted, sample_code, a.exgan_epochs)
        torch.save(dict(G=Gx.state_dict(), D=Dx.state_dict()), out / "exgan.pt")
        pd.DataFrame(hist).to_csv(out / "exgan_history.csv", index=False)

    if run("sample"):
        checks(Gx, codec, code_for_tau, sample_code, X, y, thr, out, int(a.n_synthetic * (y > thr).sum()))


if __name__ == "__main__":
    main()
