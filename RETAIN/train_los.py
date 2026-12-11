"""Train RETAIN to predict length of stay (days) and score prolonged stays.

Usage:
    python train_los.py --sequences S --manifest M --case 3 --out runs/name [options]

Settings can come from a JSON file written by tune_los.py (--config); any
option given on the command line overrides it.

--augment adds extra prolonged stays to the training split only:
    oversample  copies of real prolonged training stays
    exgan       synthetic stays from exgan.py (--augment_file)
Validation and test always stay real. The PLOS cutoff is fixed at the value
from the real training stays, so added stays cannot move it.
"""
import csv
import hashlib
import json
import os
import subprocess
import time
from pathlib import Path

import numpy as np
import torch
import torch.nn.functional as F
from torch.nn.utils.rnn import pad_sequence
from torch.utils.data import DataLoader, Sampler
from sklearn.metrics import roc_auc_score, average_precision_score

from audit import arguments, load, prepare
from model import RETAIN, retain_dropout

DEFAULTS = dict(target="raw", loss="mse", long_weight=1.0, emb=128, hidden=64, keep=0.9,
                lr=1e-3, wd=0.01, batch=32, epochs=100, patience=10)


def collate(samples):
    ids, xs, ts, ys = zip(*samples)
    return (ids, pad_sequence([torch.as_tensor(x) for x in xs], batch_first=True),
            pad_sequence([torch.as_tensor(t) for t in ts], batch_first=True),
            torch.tensor([len(x) for x in xs]), torch.tensor(ys, dtype=torch.float32))


def score(rows, threshold):
    y = np.asarray([r[1] for r in rows]); p = np.asarray([r[2] for r in rows])

    def err(mask):
        e = p[mask] - y[mask]
        if not len(e):
            return dict(n=0, mae_days=None, rmse_days=None)
        return dict(n=int(mask.sum()), mae_days=float(abs(e).mean()), rmse_days=float(np.sqrt((e ** 2).mean())))

    long = y > threshold
    res = dict(overall=err(np.ones(len(y), dtype=bool)), plos=err(long), normal=err(~long))
    # predicted days used as a ranking score, not a calibrated probability
    if len(np.unique(long)) == 2:
        res["plos_ranking"] = dict(auroc=float(roc_auc_score(long, p)), auprc=float(average_precision_score(long, p)))
    else:
        res["plos_ranking"] = dict(auroc=None, auprc=None)
    return res


def fast_forward(model, x, lengths, times):
    """RETAIN output for each sequence's last visit only.

    model.forward computes attention for every prefix 1..T and keeps the one at
    lengths-1. This computes just that one prefix per sequence: reverse the real
    visits, run both GRUs, reverse back. Same numbers, about T times less work.
    """
    emb = model.embed_visits(x)
    temb = torch.cat([emb, times.unsqueeze(-1)], -1) if model.use_time else emb
    B, T = emb.shape[:2]
    ar = torch.arange(T).unsqueeze(0).expand(B, T)
    mask = ar < lengths.unsqueeze(1)
    idx = torch.where(mask, (lengths.unsqueeze(1) - 1 - ar).clamp(min=0), ar)
    rev = temb.gather(1, idx.unsqueeze(-1).expand_as(temb))
    h_a = model.gru_alpha(rev); h_b = model.gru_beta(rev)
    h_a = h_a.gather(1, idx.unsqueeze(-1).expand_as(h_a)) * 0.5
    h_b = h_b.gather(1, idx.unsqueeze(-1).expand_as(h_b)) * 0.5
    alpha = torch.softmax(model.w_alpha(h_a).squeeze(-1).masked_fill(~mask, float("-inf")), 1)
    beta = torch.tanh(model.W_beta(h_b))
    c = (alpha.unsqueeze(-1) * beta * emb).sum(1)
    if model.keep_prob_context < 1.0:
        c = retain_dropout(c, model.keep_prob_context, model.training, model._dropout_rng)
    return model.w_output(c).squeeze(-1)


class LengthBatches(Sampler):
    """Batches of sequences with similar length, in shuffled order each epoch.

    Most sequences have 1-3 visits but a few have 60+, so random batches get
    padded to the longest one. Grouping by length makes an epoch ~5x faster.
    """
    def __init__(self, rows, batch, seed):
        self.lens = np.array([len(r[1]) for r in rows]); self.batch = batch
        self.rng = np.random.RandomState(seed)

    def __iter__(self):
        idx = self.rng.permutation(len(self.lens))
        idx = idx[np.argsort(self.lens[idx], kind="stable")]
        batches = [idx[i:i + self.batch].tolist() for i in range(0, len(idx), self.batch)]
        self.rng.shuffle(batches)
        return iter(batches)

    def __len__(self):
        return (len(self.lens) + self.batch - 1) // self.batch


def to_days(out, cfg):
    if cfg["loss"] == "poisson":
        return out.clamp(max=7).exp()
    return out.expm1() if cfg["target"] == "log1p" else out


@torch.no_grad()
def predict(model, rows, cfg):
    model.eval(); res = []
    order = np.argsort([len(r[1]) for r in rows], kind="stable")
    for ids, x, t, lengths, days in DataLoader([rows[i] for i in order], 256, collate_fn=collate):
        p = to_days(fast_forward(model, x, lengths, t), cfg).clamp_min(0)
        res.extend(zip(ids, days.tolist(), p.tolist()))
    return res


def build_model(width, cfg):
    return RETAIN(input_dim_size=width, emb_dim_size=cfg["emb"], alpha_hidden_size=cfg["hidden"],
                  beta_hidden_size=cfg["hidden"], use_time=True, keep_prob_emb=cfg["keep"], keep_prob_context=cfg["keep"])


def fit(data, summary, cfg, seed, verbose=False, on_epoch=None):
    """Train on data['train'], keep the epoch with the lowest validation RMSE (days).

    on_epoch(epoch, valid_rmse) is called after each epoch; tune_los.py uses it
    for Optuna pruning.
    """
    torch.manual_seed(seed); np.random.seed(seed)
    model = build_model(summary["feature_width"], cfg)
    ys = np.asarray([r[3] for r in data["train"]], float)
    with torch.no_grad():
        if cfg["loss"] == "poisson":
            start = np.log(ys.mean())
        else:
            start = np.log1p(ys).mean() if cfg["target"] == "log1p" else ys.mean()
        model.w_output.bias.fill_(float(start))
    opt = torch.optim.AdamW(model.parameters(), lr=cfg["lr"], weight_decay=cfg["wd"])
    loader = DataLoader(data["train"], batch_sampler=LengthBatches(data["train"], cfg["batch"], seed), collate_fn=collate)
    thr = summary["threshold_days"]
    best, best_epoch, best_state, hist = float("inf"), 0, None, []
    for epoch in range(1, cfg["epochs"] + 1):
        model.train(); t0 = time.time()
        for _, x, t, lengths, days in loader:
            opt.zero_grad()
            out = fast_forward(model, x, lengths, t)
            w = 1 + (cfg["long_weight"] - 1) * (days > thr).float()
            if cfg["loss"] == "poisson":
                l = F.poisson_nll_loss(out.clamp(max=7), days, log_input=True, reduction="none")
            else:
                target = days.log1p() if cfg["target"] == "log1p" else days
                l = (out - target) ** 2
            loss = (l * w).sum() / w.sum()
            if not torch.isfinite(loss):
                raise ValueError("non-finite training loss")
            loss.backward(); torch.nn.utils.clip_grad_norm_(model.parameters(), 5.); opt.step()
        v = score(predict(model, data["valid"], cfg), thr)
        rmse = v["overall"]["rmse_days"]
        hist.append(dict(epoch=epoch, valid_rmse=rmse, valid_mae=v["overall"]["mae_days"],
                         valid_plos_mae=v["plos"]["mae_days"], secs=round(time.time() - t0, 1)))
        if verbose:
            print(hist[-1], flush=True)
        if rmse < best - 1e-4:
            best, best_epoch = rmse, epoch
            best_state = {k: t_.clone() for k, t_ in model.state_dict().items()}
        if on_epoch:
            on_epoch(epoch, rmse)
        if epoch - best_epoch >= cfg["patience"]:
            break
    model.load_state_dict(best_state)
    return model, best_epoch, best, hist


def add_stays(seqs, manifest, X, y, tag, seed=0):
    """Return copies of seqs/manifest with extra one-visit training patients.

    Each extra stay gets an admission time drawn from real training admissions,
    so audit.prepare still sees train < valid < test in time.
    """
    seqs = dict(seqs); manifest = list(manifest)
    times = [r["admittime"] for r in manifest if r["split"] == "train"]
    rng = np.random.RandomState(seed)
    for i, (x, yv) in enumerate(zip(X, y)):
        pid = f"{tag}_{i:05d}"; t = times[rng.randint(len(times))]
        seqs[pid] = {"X": np.asarray(x, np.float32)[None, :], "Y": np.array([int(yv)]), "hadm_ids": [pid]}
        manifest.append(dict(subject_id=pid, hadm_id=pid, split="train", admittime=t, latest_feature_time=t))
    return seqs, manifest


def augmented_data(args, cfg):
    import pickle
    with open(args.sequences, "rb") as f:
        seqs = pickle.load(f)
    with open(args.manifest, newline="") as f:
        manifest = list(csv.DictReader(f))
    _, real = prepare(seqs, manifest, 3)                 # real-training cutoff, before anything is added
    thr = real["threshold_days"] if args.fixed_threshold is None else args.fixed_threshold
    n_long = real["counts"]["train"]["long"]
    m = int(round(args.augment_mult * n_long))
    if args.augment == "oversample":
        split = {r["hadm_id"]: r["split"] for r in manifest}
        pool = [(s["X"][i], s["Y"][i]) for s in seqs.values() for i, h in enumerate(s["hadm_ids"])
                if split[str(h)] == "train" and s["Y"][i] > thr]
        pick = np.random.RandomState(7).choice(len(pool), m, replace=True)
        X, y = [pool[i][0] for i in pick], [pool[i][1] for i in pick]
    else:
        z = np.load(args.augment_file)
        if len(z["los"]) < m:
            raise ValueError(f"{args.augment_file} has {len(z['los'])} stays, need {m}")
        X, y = z["X"][:m], z["los"][:m]
    tag = f"{args.augment}{args.augment_mult:g}"
    seqs, manifest = add_stays(seqs, manifest, X, y, tag)
    data, summary = prepare(seqs, manifest, args.case, fixed_threshold=thr)
    real_train = [r[3] for r in data["train"] if not str(r[0]).startswith(tag + "_")]
    summary.update(augment=args.augment, augment_mult=args.augment_mult, augment_added=m,
                   real_train_mean_days=float(np.mean(real_train)))
    return data, summary


def main():
    p = arguments()
    p.add_argument("--out", required=True)
    p.add_argument("--config", help="JSON with settings, e.g. best_config.json from tune_los.py")
    p.add_argument("--seeds", type=int, nargs="+", default=[42, 43, 44])
    for k, v in DEFAULTS.items():
        p.add_argument("--" + k, type=type(v), default=None)
    p.add_argument("--augment", choices=["none", "oversample", "exgan"], default="none")
    p.add_argument("--augment_file", help="synthetic_long_stays.npz from exgan.py")
    p.add_argument("--augment_mult", type=float, default=1.0, help="stays to add, as a multiple of the real prolonged training stays")
    args = p.parse_args()

    cfg = dict(DEFAULTS)
    if args.config:
        c = json.loads(Path(args.config).read_text())
        c = dict(c.get("best_cfg", c))
        if "long_w" in c:                                 # name used in the notebook runs
            c["long_weight"] = float(c.pop("long_w"))
        cfg.update({k: v for k, v in c.items() if k in DEFAULTS})
    cfg.update({k: getattr(args, k) for k in DEFAULTS if getattr(args, k) is not None})
    if args.augment == "exgan" and not args.augment_file:
        p.error("--augment exgan needs --augment_file")

    torch.set_num_threads(os.cpu_count())
    if args.augment == "none":
        data, summary = load(args)
        base = float(np.mean([r[3] for r in data["train"]]))
    else:
        data, summary = augmented_data(args, cfg)
        base = summary["real_train_mean_days"]            # baseline: mean of the real training stays only
    out = Path(args.out); out.mkdir(parents=True, exist_ok=False)
    try:
        commit = subprocess.run(["git", "rev-parse", "--short", "HEAD"], capture_output=True, text=True,
                                cwd=Path(__file__).parent).stdout.strip()
    except OSError:
        commit = ""
    summary.update(config=cfg, git_commit=commit, input_hashes={k: hashlib.sha256(Path(getattr(args, k)).read_bytes()).hexdigest()
                                                                 for k in ["sequences", "manifest"]})
    (out / "protocol.json").write_text(json.dumps(summary, indent=2))

    thr = summary["threshold_days"]; results = []
    for seed in args.seeds:
        model, be, bv, hist = fit(data, summary, cfg, seed)
        rows = predict(model, data["test"], cfg)
        with (out / f"predictions_{seed}.csv").open("w", newline="") as f:
            w = csv.writer(f); w.writerow(["hadm_id", "true_los_days", "predicted_los_days", "true_plos"])
            w.writerows((i, y, p_, int(y > thr)) for i, y, p_ in rows)
        torch.save(dict(state_dict=model.state_dict(), cfg=cfg, seed=seed, epoch=be, threshold_days=thr,
                        width=summary["feature_width"]), out / f"retain_{seed}.pt")
        (out / f"history_{seed}.json").write_text(json.dumps(hist, indent=2))
        r = dict(seed=seed, best_epoch=be, valid_rmse_days=bv, test=score(rows, thr),
                 train_mean_baseline=score([(i, y, base) for i, y, _ in rows], thr))
        results.append(r)
        print(f"seed {seed}: epoch {be} | test MAE {r['test']['overall']['mae_days']:.2f} "
              f"RMSE {r['test']['overall']['rmse_days']:.2f} | prolonged MAE {r['test']['plos']['mae_days']:.2f} "
              f"(baseline {r['train_mean_baseline']['plos']['mae_days']:.2f})", flush=True)
    (out / "results.json").write_text(json.dumps(results, indent=2))
    print("saved", out)


if __name__ == "__main__":
    main()
