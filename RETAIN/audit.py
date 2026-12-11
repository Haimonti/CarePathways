"""Prepare one prediction per target admission from a trusted lab sequence export."""
import argparse
import csv
import json
import pickle
from datetime import datetime, timezone
from pathlib import Path

import numpy as np

SPLITS = ("train", "valid", "test")


def time_value(value):
    dt = datetime.fromisoformat(value.replace("Z", "+00:00"))
    if dt.tzinfo is None:
        dt = dt.replace(tzinfo=timezone.utc)
    return dt.timestamp()


def prepare(sequences, manifest, case, fixed_threshold=None):
    if case not in (1, 2, 3):
        raise ValueError("case must be 1, 2 or 3")
    if fixed_threshold is not None and (not np.isfinite(fixed_threshold) or fixed_threshold <= 0):
        raise ValueError("Invalid fixed threshold")
    rows = {}
    by_patient = {}
    periods = {s: [] for s in SPLITS}
    for row in manifest:
        patient, visit, split = row["subject_id"], row["hadm_id"], row["split"]
        if split not in periods or visit in rows or by_patient.setdefault(patient, split) != split:
            raise ValueError("Invalid split, duplicate encounter, or patient crossing splits")
        start = time_value(row["admittime"])
        if time_value(row["latest_feature_time"]) > start:
            raise ValueError("Feature timestamp falls after admission")
        rows[visit] = (patient, split, start)
        periods[split].append(start)
    if not all(periods.values()) or any(max(periods[a]) >= min(periods[b]) for a,b in zip(SPLITS,SPLITS[1:])):
        raise ValueError("Expected three temporally ordered nonempty splits")
    data = {s: [] for s in SPLITS}
    seen = set()
    width = None
    for patient, seq in sequences.items():
        arr = np.asarray(seq["X"], dtype=np.float32)
        labels = np.asarray(seq["Y"], dtype=float)
        ids = [str(x) for x in seq["hadm_ids"]]
        if arr.ndim != 2 or not len(ids) or len(ids) != len(arr) or labels.shape != (len(ids),):
            raise ValueError("Sequence shape does not match admission IDs")
        if not np.isfinite(arr).all() or not np.isfinite(labels).all() or np.any(labels<=0) or np.any(labels>500):
            raise ValueError("Invalid features or LOS outside documented cohort bounds")
        if width is None:
            width = arr.shape[1]
        if not width or width != arr.shape[1]:
            raise ValueError("Inconsistent feature width")
        if not np.equal(labels, np.floor(labels)).all():
            raise ValueError("Srishti compatibility requires completed-day LOS; derive from timestamps first")
        times = []
        for i, visit in enumerate(ids):
            if visit not in rows or visit in seen or rows[visit][0] != str(patient):
                raise ValueError("Missing, repeated or mismatched encounter")
            seen.add(visit)
            _, split, start = rows[visit]
            if times and start <= times[-1]:
                raise ValueError("Resolve unsorted or simultaneous admissions before running")
            times.append(start)
            gaps = np.log1p((start - np.asarray(times)) / 86400).astype(np.float32)
            data[split].append((visit,arr[:i+1],gaps,labels[i]))
    if seen != set(rows):
        raise ValueError("Manifest and feature export must cover exactly the same encounters")
    train_y = np.array([r[3] for r in data["train"]])
    threshold = float(train_y.mean() + 2*train_y.std(ddof=0))
    if fixed_threshold is not None:
        threshold = float(fixed_threshold)
    counts = {}
    for split in SPLITS:
        original = data[split]
        long_rows = [r for r in original if r[3] > threshold]
        if case == 1 or (case == 2 and split != "train"):
            data[split] = long_rows
        counts[split] = dict(patients=len(set(rows[r[0]][0] for r in original)),
                             eligible=len(original), long=len(long_rows), scored=len(data[split]))
        if not data[split]:
            raise ValueError(f"No usable examples for case {case} in {split}")
    return data, dict(threshold_days=threshold, case=case, counts=counts, feature_width=width,
        threshold_source="explicit_reference" if fixed_threshold is not None else "training_only",
        train_mean_days=float(train_y.mean()), train_population_sd_days=float(train_y.std(ddof=0)),
        los_unit="completed_days", plos_operator=">")


def load(args):
    with open(args.sequences,"rb") as f:
        seq = pickle.load(f)  # Trusted lab exports only.
    with open(args.manifest,newline="") as f:
        return prepare(seq, list(csv.DictReader(f)), args.case, args.fixed_threshold)


def arguments():
    p = argparse.ArgumentParser()
    p.add_argument("--sequences",required=True)
    p.add_argument("--manifest",required=True)
    p.add_argument("--case",type=int,choices=[1,2,3],required=True)
    p.add_argument("--fixed-threshold", type=float, help="Reference-run cutoff only; e.g. 14.96. Default: training mean + 2 population SD")
    return p


if __name__ == "__main__":
    print(json.dumps(load(arguments().parse_args())[1], indent=2))
