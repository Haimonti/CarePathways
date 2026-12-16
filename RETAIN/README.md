RETAIN for length of stay on Synthea
=========================================

Status: on hold (16 Dec 2026)

I have taken the code down for now. I ran into some problems while working on it and the model is not giving the results we need yet, so I don't want anyone to build on it as it is. It will come back once the issues below are sorted out.

The previous version is still in the git history, at commit 45a65aa.

#### What this was

RETAIN predicting how many days an inpatient admission will last, on Synthea data, with a focus on prolonged stays (PLOS). PLOS was defined from the training stays only, as mean + 2 SD of LOS (13.76 days on the 20k-patient export). Results were reported for the three cases used in the group:

	Case 1: train on prolonged stays, test on prolonged stays
	Case 2: train on all stays, test on prolonged stays
	Case 3: train on all stays, test on all stays

ExGAN was then used to generate synthetic prolonged stays and add them to the training data.

#### Problems

1. Prolonged stays are still predicted badly. In the test set they last about 20.5 days on average, and the model predicts about 7. Tuning with Optuna did not change this.

2. Adding ExGAN stays to training did not help more than just repeating the real prolonged stays, and in Case 1 it made the error worse.

3. The synthetic stays are not realistic enough. A simple classifier can tell them apart from real stays, and stays asked for longer than about 18 days come out wrong.

My guess at the moment is that the features known at admission don't say enough about how long a long stay will last, and that the ExGAN part needs to be checked before its stays are useful. I haven't confirmed either yet.

#### Relevant papers

RETAIN:

	Edward Choi, Mohammad Taha Bahadori, Joshua A. Kulas, Andy Schuetz, Walter F. Stewart, Jimeng Sun.
	RETAIN: An Interpretable Predictive Model for Healthcare using Reverse Time Attention Mechanism. NIPS 2016.
	Code: https://github.com/mp2893/retain

ExGAN:

	Siddharth Bhatia, Arjit Jain, Bryan Hooi.
	ExGAN: Adversarial Generation of Extreme Samples. AAAI 2021. arXiv:2009.08454
	Code: https://github.com/Stream-AD/ExGAN
