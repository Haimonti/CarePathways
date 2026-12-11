"""Optuna search over RETAIN settings, scored on the validation set.

Usage:
    python tune_los.py --sequences S --manifest M --case 3 --out runs/tune_name [--trials 30] [--minutes 100]

Objective: validation RMSE in days for one seed. Weak trials are stopped early
(median pruner). Writes trials.csv after every trial and best_config.json at the
end; pass that file to train_los.py with --config.
"""
import json
import os
from pathlib import Path

import optuna
import pandas as pd
import torch

from audit import arguments, load
from train_los import DEFAULTS, fit

# first trial: the settings used before the search
START = dict(lr=1e-3, emb=128, hidden=64, keep=0.9, wd=1e-4, batch=64, loss="poisson", long_weight=1.0)


def suggest(trial):
    return dict(lr=trial.suggest_float("lr", 2e-4, 5e-3, log=True),
                emb=trial.suggest_categorical("emb", [32, 64, 128]),
                hidden=trial.suggest_categorical("hidden", [32, 64, 128]),
                keep=trial.suggest_categorical("keep", [0.7, 0.8, 0.9, 1.0]),
                wd=trial.suggest_float("wd", 1e-6, 1e-2, log=True),
                batch=trial.suggest_categorical("batch", [32, 64, 128]),
                loss=trial.suggest_categorical("loss", ["mse", "poisson"]),
                long_weight=trial.suggest_categorical("long_weight", [1.0, 2.0, 4.0, 8.0]))


def main():
    p = arguments()
    p.add_argument("--out", required=True)
    p.add_argument("--seed", type=int, default=42)
    p.add_argument("--trials", type=int, default=30)
    p.add_argument("--minutes", type=float, default=100)
    p.add_argument("--epochs", type=int, default=40)
    p.add_argument("--patience", type=int, default=6)
    args = p.parse_args()
    out = Path(args.out); out.mkdir(parents=True, exist_ok=False)
    torch.set_num_threads(os.cpu_count())
    data, summary = load(args)
    optuna.logging.set_verbosity(optuna.logging.WARNING)

    def objective(trial):
        cfg = {**DEFAULTS, "target": "raw", "epochs": args.epochs, "patience": args.patience, **suggest(trial)}

        def report(epoch, rmse):
            trial.report(rmse, epoch)
            if trial.should_prune():
                raise optuna.TrialPruned()

        _, be, best, hist = fit(data, summary, cfg, args.seed, on_epoch=report)
        trial.set_user_attr("best_epoch", be)
        trial.set_user_attr("valid_mae", hist[be - 1]["valid_mae"])
        trial.set_user_attr("valid_plos_mae", hist[be - 1]["valid_plos_mae"])
        return best

    def save(study, trial):
        rows = [dict(trial=t.number, state=t.state.name, valid_rmse=t.value, **t.params, **t.user_attrs) for t in study.trials]
        pd.DataFrame(rows).to_csv(out / "trials.csv", index=False)
        if trial.state.name == "COMPLETE":
            print(f"trial {trial.number}: valid RMSE {trial.value:.3f}, prolonged MAE "
                  f"{trial.user_attrs['valid_plos_mae']:.2f}, epoch {trial.user_attrs['best_epoch']}, {trial.params}", flush=True)
        else:
            print(f"trial {trial.number}: {trial.state.name}", flush=True)

    study = optuna.create_study(direction="minimize", sampler=optuna.samplers.TPESampler(seed=42),
                                pruner=optuna.pruners.MedianPruner(n_startup_trials=5, n_warmup_steps=4))
    study.enqueue_trial(START)
    study.optimize(objective, n_trials=args.trials, timeout=args.minutes * 60, callbacks=[save])
    best = {**DEFAULTS, "target": "raw", **START, **study.best_params}
    (out / "best_config.json").write_text(json.dumps(dict(best_cfg=best, valid_rmse=study.best_value), indent=2))
    print("best:", best, "| valid RMSE", round(study.best_value, 3))


if __name__ == "__main__":
    main()
