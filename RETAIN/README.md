RETAIN for length of stay on Synthea
=========================================

[![Open in Colab](https://colab.research.google.com/assets/colab-badge.svg)](https://colab.research.google.com/github/Haimonti/CarePathways/blob/Retain-Modified/RETAIN/RETAIN-PLOS-Colab.ipynb)

This code predicts how many days an inpatient admission will last, using RETAIN on Synthea data, and reports how well prolonged stays (PLOS) are predicted. It is the RETAIN baseline for the clinical outcome prediction group (Prof. Haimonti Dutta, University at Buffalo).

PLOS is defined from the training stays only: mean + 2 SD of training LOS (13.76 days on the 20k-patient export). Results are reported for the three cases used in the group:

	Case 1: train on prolonged stays, test on prolonged stays
	Case 2: train on all stays, test on prolonged stays
	Case 3: train on all stays, test on all stays

#### Relevant papers

RETAIN:

	Edward Choi, Mohammad Taha Bahadori, Joshua A. Kulas, Andy Schuetz, Walter F. Stewart, Jimeng Sun.
	RETAIN: An Interpretable Predictive Model for Healthcare using Reverse Time Attention Mechanism. NIPS 2016.
	Code: https://github.com/mp2893/retain (model.py here is a PyTorch port of retain.py)

ExGAN, used to generate synthetic prolonged stays:

	Siddharth Bhatia, Arjit Jain, Bryan Hooi.
	ExGAN: Adversarial Generation of Extreme Samples. AAAI 2021. arXiv:2009.08454
	Code: https://github.com/Stream-AD/ExGAN

#### Files

	process_synthea.py   Synthea CSVs -> sequences.pkl, assignments.csv, feature_spec.json
	audit.py             checks the split and builds the train/valid/test sets for each case
	model.py             RETAIN
	train_los.py         trains RETAIN and writes predictions and scores
	tune_los.py          Optuna search on the validation set
	exgan.py             ExGAN for admissions, writes synthetic_long_stays.npz
	los_labels.py        LOS in completed days, PLOS cutoff
	test_*.py            unit tests (python -m unittest discover -v); last run in TEST_RESULTS.txt
	RETAIN-PLOS-Colab.ipynb   runs the steps below in Colab

#### Running

**STEP 1: Installation**

Python 3.10+, then

	pip install -r requirements.txt
	python -m unittest discover -v

In Colab, open the notebook from the badge above. It mounts Google Drive (where the data and results live) and clones this branch.

**STEP 2: Build the input files**

Generate a Synthea population and export it as CSV. Then

	python process_synthea.py <synthea_csv_dir> <out_dir> --features v2

Patients are split by the date of their first stay: earliest 70% train, next 15% validation, latest 15% test. Stays that cross a split boundary are dropped. `--features basic` gives the 6 inputs from the first runs (age, number of earlier visits, weekday and month of admission). `--features v2` adds what is known when the patient is admitted: demographics, encounter type, reason for admission, earlier stays, visits in the past year, and conditions and medications recorded before the admission. Nothing from during the stay is used, and code lists and scaling come from the training split only.

**STEP 3: Train RETAIN**

	python train_los.py --sequences <out_dir>/sequences.pkl --manifest <out_dir>/assignments.csv --case 3 --out runs/case3_v2

Main options: `--loss mse|poisson`, `--long_weight` (extra weight on prolonged stays in the loss), `--emb`, `--hidden`, `--keep` (1 - dropout), `--lr`, `--wd`, `--batch`, `--epochs`, `--patience`, `--seeds`. The epoch with the lowest validation RMSE is kept and the test set is scored once. Each run folder has protocol.json (settings, git commit, input hashes), predictions_<seed>.csv, history_<seed>.json, retain_<seed>.pt and results.json. results.json compares every seed with predicting the training mean.

**STEP 4 (optional): Tune**

	python tune_los.py --sequences ... --manifest ... --case 3 --out runs/tune_v2
	python train_los.py ... --config runs/tune_v2/best_config.json

**STEP 5 (optional): Add synthetic prolonged stays with ExGAN**

	python exgan.py <out_dir>/sequences.pkl <out_dir>/assignments.csv runs/exgan
	python train_los.py ... --augment exgan --augment_file runs/exgan/synthetic_long_stays.npz --augment_mult 1

exgan.py trains a plain GAN, shifts it toward long stays (c = 0.75, k = 10), fits a generalized Pareto distribution to the longest real stays, and trains the conditional ExGAN generator. It then writes synthetic prolonged stays and checks.json: how close generated stays are to the requested length, whether a classifier can tell synthetic from real stays, and whether any synthetic stay copies a real patient. The GANs only see the training split. `--augment oversample` adds copies of real prolonged training stays instead, which is the comparison any augmentation has to beat. Validation and test are never changed, and the PLOS cutoff stays at its real-data value. The top of exgan.py lists where it differs from the original ExGAN code.

#### Input format

process_synthea.py writes these, but any data in the same format works.

sequences.pkl is a dictionary keyed by patient id:

	{'patient_1': {'X': array [visits, features], 'Y': [5, 18], 'hadm_ids': ['adm_1', 'adm_2']}}

Y is LOS in completed days (`los_labels.completed_los`), one value per admission. X has to be built with transformations fitted on the training split only, and must not contain anything recorded after admission.

assignments.csv has the columns `subject_id,hadm_id,split,admittime,latest_feature_time`. split is train, valid or test. audit.py stops with an error if a patient appears in two splits, if the train, valid and test admission windows overlap, if a patient's admissions are out of order, or if a feature time is later than the admission. Each admission is predicted from its own history: the visits up to and including it, with t = log1p(days from each visit to that admission).

Only load pickle files you made yourself.

#### Differences from Srishti's pipeline

Same LOS definition: `(dischtime - admittime).dt.days`, kept if 0 < LOS <= 500, population SD, strict `>` for PLOS. Her notebooks compute the PLOS cutoff on all data before splitting (14.96 days); here it comes from the training split only. `--fixed-threshold 14.96` reproduces her cutoff on her dataset; don't use it for new data.

#### Data

Data and results stay on Google Drive and are not in this repo (see .gitignore).
