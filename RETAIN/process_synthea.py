"""Build RETAIN input files from a Synthea CSV export.

Usage:
    python process_synthea.py <raw_csv_dir> <out_dir> [--features basic|v2]

Writes sequences.pkl, assignments.csv and feature_spec.json to out_dir.

basic: the 6 admission-time inputs used in the first runs (age, prior visits,
       weekday and month of admission).
v2:    basic + demographics, encounter type, reason for admission, earlier
       stays, visits in the past year, and conditions/medications recorded
       before the admission. Nothing recorded during the stay is used.
       Code lists and scaling come from training admissions only.
"""
import argparse
import json
import pickle
from collections import Counter
from pathlib import Path

import numpy as np
import pandas as pd

import audit

BASIC = ["age_scaled", "log_prior_visits", "weekday_sin", "weekday_cos", "month_sin", "month_cos"]
VISIT_TYPES = ["emergency", "urgentcare", "ambulatory", "outpatient", "wellness", "inpatient"]
DAY = np.timedelta64(1, "D")


def load_cohort(raw):
    patients = pd.read_csv(raw / "patients.csv", usecols=["Id", "BIRTHDATE", "GENDER", "RACE", "ETHNICITY", "MARITAL"])
    enc = pd.read_csv(raw / "encounters.csv", usecols=["Id", "PATIENT", "START", "STOP", "ENCOUNTERCLASS", "CODE", "REASONCODE"])
    enc["START"] = pd.to_datetime(enc.START, utc=True, errors="coerce")
    enc["STOP"] = pd.to_datetime(enc.STOP, utc=True, errors="coerce")

    df = enc[enc.ENCOUNTERCLASS.eq("inpatient")].rename(columns={"Id": "hadm_id", "PATIENT": "subject_id"})
    df = df.merge(patients.rename(columns={"Id": "subject_id"}), on="subject_id", validate="many_to_one")
    df["BIRTHDATE"] = pd.to_datetime(df.BIRTHDATE, utc=True, errors="coerce")
    df = df.dropna(subset=["START", "STOP", "BIRTHDATE"]).copy()
    df["los"] = (df.STOP - df.START).dt.days
    df = df[df.los.between(1, 500) & df.START.dt.year.ge(1990)]
    df = df.sort_values(["subject_id", "START", "hadm_id"]).reset_index(drop=True)
    assert df.hadm_id.is_unique, "duplicate admission ids"
    if df.duplicated(["subject_id", "START"]).any():
        raise ValueError("two admissions start at the same time; decide how to merge them first")
    return df, enc


def split_by_time(df):
    # Patients go to train / valid / test by the date of their first stay (70 / 15 / 15).
    first = df.groupby("subject_id").START.min()
    cut1, cut2 = first.quantile(0.70), first.quantile(0.85)
    split = pd.Series("test", index=first.index)
    split[first < cut2] = "valid"
    split[first < cut1] = "train"
    df["split"] = df.subject_id.map(split)
    df["prior_visits"] = df.groupby("subject_id").cumcount()
    return df, cut1, cut2


def keep_inside_windows(df, cut1, cut2):
    # Drop stays that cross a split boundary, so no split sees the future of another.
    keep = (((df.split == "train") & (df.STOP < cut1))
            | ((df.split == "valid") & (df.START >= cut1) & (df.STOP < cut2))
            | ((df.split == "test") & (df.START >= cut2)))
    return df[keep].reset_index(drop=True)


def add_basic(df):
    age = (df.START - df.BIRTHDATE).dt.total_seconds() / (365.2425 * 86400)
    wd, mo = df.START.dt.dayofweek, df.START.dt.month - 1
    df["age_scaled"] = age / 100
    df["log_prior_visits"] = np.log1p(df.prior_visits)
    df["weekday_sin"], df["weekday_cos"] = np.sin(2 * np.pi * wd / 7), np.cos(2 * np.pi * wd / 7)
    df["month_sin"], df["month_cos"] = np.sin(2 * np.pi * mo / 12), np.cos(2 * np.pi * mo / 12)
    return df


def add_prior_stays(df):
    # Uses only earlier stays that had ended by this admission.
    start, stop, los = df.START.values, df.STOP.values, df.los.values.astype(float)
    out = np.full((len(df), 5), np.nan)
    for idx in df.groupby("subject_id").indices.values():
        for k, i in enumerate(idx[1:], 1):
            j = idx[:k]
            done = stop[j] <= start[i]
            if done.any():
                l = los[j][done]
                out[i] = [l[-1], l.mean(), l.max(), (l >= 14).sum(), (start[i] - stop[j][done].max()) / DAY]
    for c, name in enumerate(["prev_los", "mean_prior_los", "max_prior_los", "n_prior_long", "days_since_discharge"]):
        df[name] = out[:, c]
    return df


def count_in_past_year(times_by_patient, df):
    adm = df.START.values
    out = np.zeros(len(df))
    for p, idx in df.groupby("subject_id").indices.items():
        t = times_by_patient.get(p)
        if t is not None and len(t):
            out[idx] = np.searchsorted(t, adm[idx]) - np.searchsorted(t, adm[idx] - 365 * DAY)
    return out


def codes_before_admission(table, df, raw, active_only):
    pids = set(df.subject_id)
    cols = ["START", "STOP", "PATIENT", "ENCOUNTER", "CODE"] if active_only else ["START", "PATIENT", "ENCOUNTER", "CODE"]
    t = pd.read_csv(raw / table, usecols=cols)
    t = t[t.PATIENT.isin(pids)].copy()
    t["START"] = pd.to_datetime(t.START, utc=True, errors="coerce")
    adm = df[["hadm_id", "subject_id", "START"]].rename(columns={"subject_id": "PATIENT", "START": "ADM"})
    m = t.merge(adm, on="PATIENT")
    m = m[m.ENCOUNTER != m.hadm_id]                       # nothing recorded during this stay
    if active_only:                                       # medications still running at admission
        m["STOP"] = pd.to_datetime(m.STOP, utc=True, errors="coerce")
        m = m[(m.START < m.ADM) & (m.STOP.isna() | (m.STOP > m.ADM))]
    else:                                                 # conditions first seen before the admission day
        m = m[m.START < m.ADM.dt.normalize()]
    return m.groupby("hadm_id").CODE.agg(lambda s: set(s.astype(str))).to_dict()


def top_codes(sets, hadm_ids, k, min_count=20):
    c = Counter()
    for h in hadm_ids:
        c.update(sets.get(h, ()))
    ranked = sorted(c.items(), key=lambda kv: (-kv[1], kv[0]))   # ties broken by code, so reruns match
    return [code for code, n in ranked[:k] if n >= min_count]


def top_values(col, k, min_count=20):
    vc = col.astype(str).value_counts()
    vc = vc[vc >= min_count]
    return sorted(vc.index, key=lambda v: (-vc[v], v))[:k]


def add_v2(df, enc, raw):
    pids = set(df.subject_id)
    tr = df.split.eq("train").values

    other = enc[enc.PATIENT.isin(pids)].dropna(subset=["START"]).sort_values(["PATIENT", "START"])
    util = {}
    for cls in VISIT_TYPES:
        sub = other[other.ENCOUNTERCLASS == cls]
        util[cls] = count_in_past_year({p: g.START.values for p, g in sub.groupby("PATIENT")}, df)

    procs = pd.concat(ch[ch.PATIENT.isin(pids)] for ch in
                      pd.read_csv(raw / "procedures.csv", usecols=["START", "PATIENT"], chunksize=2_000_000))
    procs["START"] = pd.to_datetime(procs.START, utc=True, errors="coerce")
    procs = procs.dropna().sort_values(["PATIENT", "START"])
    n_proc = count_in_past_year({p: g.START.values for p, g in procs.groupby("PATIENT")}, df)

    cond = codes_before_admission("conditions.csv", df, raw, active_only=False)
    med = codes_before_admission("medications.csv", df, raw, active_only=True)

    df["enc_code"] = df.CODE.astype(str)
    df["reason"] = df.REASONCODE.fillna(0).astype("int64").astype(str).replace("0", "none")
    cats = {c: top_values(df.loc[tr, c], k) for c, k in
            [("reason", 60), ("enc_code", 30), ("GENDER", 5), ("RACE", 10), ("ETHNICITY", 5), ("MARITAL", 10)]}
    train_ids = df.hadm_id.values[tr]
    cond_vocab, med_vocab = top_codes(cond, train_ids, 150), top_codes(med, train_ids, 100)

    num = pd.DataFrame({
        "log_prev_los": np.log1p(df.prev_los.fillna(0)),
        "log_mean_prior_los": np.log1p(df.mean_prior_los.fillna(0)),
        "log_max_prior_los": np.log1p(df.max_prior_los.fillna(0)),
        "log_n_prior_long": np.log1p(df.n_prior_long.fillna(0)),
        "has_prior_stay": df.prev_los.notna().astype(float),
        "log_days_since_discharge": np.log1p(df.days_since_discharge.fillna(0).clip(lower=0)),
        **{f"log_{c}_365d": np.log1p(util[c]) for c in VISIT_TYPES},
        "log_procs_365d": np.log1p(n_proc),
        "log_n_conditions": np.log1p([len(cond.get(h, ())) for h in df.hadm_id]),
        "log_n_meds": np.log1p([len(med.get(h, ())) for h in df.hadm_id]),
    })
    num = (num - num[tr].mean()) / num[tr].std().replace(0, 1)

    blocks, names = [df[BASIC].to_numpy(np.float32), num.to_numpy(np.float32)], BASIC + list(num.columns)
    for col, vocab in cats.items():
        M = np.zeros((len(df), len(vocab) + 1), np.float32)
        pos = {v: i for i, v in enumerate(vocab)}
        M[np.arange(len(df)), [pos.get(v, len(vocab)) for v in df[col].astype(str)]] = 1
        blocks.append(M)
        names += [f"{col}={v}" for v in vocab] + [f"{col}=other"]
    for label, sets, vocab in [("cond", cond, cond_vocab), ("med", med, med_vocab)]:
        M = np.zeros((len(df), len(vocab)), np.float32)
        pos = {v: i for i, v in enumerate(vocab)}
        for r, h in enumerate(df.hadm_id.values):
            for code in sets.get(h, ()):
                if code in pos:
                    M[r, pos[code]] = 1
        blocks.append(M)
        names += [f"{label}={v}" for v in vocab]
    return np.hstack(blocks), names


def save(df, X, names, out, extra):
    out.mkdir(parents=True, exist_ok=True)
    seqs = {}
    for pid, idx in df.groupby("subject_id", sort=False).indices.items():
        seqs[str(pid)] = {"X": X[idx], "Y": df.los.values[idx].astype(np.int64),
                          "hadm_ids": df.hadm_id.values[idx].astype(str).tolist()}
    with open(out / "sequences.pkl", "wb") as f:
        pickle.dump(seqs, f, protocol=pickle.HIGHEST_PROTOCOL)
    man = df[["subject_id", "hadm_id", "split"]].copy()
    man["admittime"] = df.START.map(lambda x: x.isoformat())
    man["latest_feature_time"] = man.admittime
    man.to_csv(out / "assignments.csv", index=False)
    (out / "feature_spec.json").write_text(json.dumps({"feature_names": names, "width": int(X.shape[1]), **extra}, indent=2))
    return seqs, man


def main():
    p = argparse.ArgumentParser()
    p.add_argument("raw_csv", help="folder with the Synthea CSV export")
    p.add_argument("out", help="output folder")
    p.add_argument("--features", choices=["basic", "v2"], default="v2")
    a = p.parse_args()
    raw, out = Path(a.raw_csv), Path(a.out)

    df, enc = load_cohort(raw)
    print("eligible inpatient stays:", len(df))
    df, cut1, cut2 = split_by_time(df)
    if a.features == "v2":
        df = add_prior_stays(df)              # before the window filter: earlier stays are history either way
    n = len(df)
    df = keep_inside_windows(df, cut1, cut2)
    print("dropped at split boundaries:", n - len(df), "| per split:", df.split.value_counts().to_dict())
    df = add_basic(df)
    if a.features == "basic":
        X, names = df[BASIC].to_numpy(np.float32), BASIC
    else:
        X, names = add_v2(df, enc, raw)
    seqs, man = save(df, X, names, out, dict(features=a.features, train_valid_boundary=cut1.isoformat(),
                                             valid_test_boundary=cut2.isoformat()))
    _, summary = audit.prepare(seqs, man.astype(str).to_dict("records"), 3)
    print("features:", X.shape[1], "| PLOS cutoff (train):", round(summary["threshold_days"], 3), "| counts:", summary["counts"])


if __name__ == "__main__":
    main()
