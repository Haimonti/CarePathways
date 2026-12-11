import unittest
import tempfile
from pathlib import Path
import numpy as np
import torch
from model import RETAIN
from los_labels import completed_los, fit_threshold
from audit import prepare
import test_audit
from train_los import DEFAULTS, collate, fast_forward, fit, predict, score, add_stays


class LOSChecks(unittest.TestCase):
    def test_days_and_threshold(self):
        self.assertEqual(completed_los('2026-01-01T00:00:00', '2026-01-06T18:00:00'), 5)
        self.assertAlmostEqual(fit_threshold([2, 2, 30]), np.mean([2, 2, 30]) + 2 * np.std([2, 2, 30]))
        for stop in ['2026-01-01T12:00:00', '2025-01-01T00:00:00']:
            with self.assertRaises(ValueError):
                completed_los('2026-01-01T00:00:00', stop)

    def test_attention_regression_and_binary(self):
        torch.manual_seed(42); m = RETAIN(3, 8, 4, 4, keep_prob_emb=1, keep_prob_context=1).eval()
        x = torch.randn(2, 3, 3); lengths = torch.tensor([2, 3])
        r = m(x, lengths, regression=True)
        a = m(x, lengths, return_attention=True, regression=True)[0]
        torch.testing.assert_close(r, a)
        torch.testing.assert_close(m(x, lengths), r.sigmoid())
        x[0, 2] = 1000
        torch.testing.assert_close(m(x, lengths, regression=True), r)

    def test_fast_forward_matches_forward(self):
        torch.manual_seed(0); np.random.seed(0)
        m = RETAIN(5, 8, 4, 4, use_time=True, keep_prob_emb=1, keep_prob_context=1).eval()
        x = torch.randn(4, 6, 5); t = torch.rand(4, 6); lengths = torch.tensor([1, 6, 3, 2])
        with torch.no_grad():
            torch.testing.assert_close(fast_forward(m, x, lengths, t), m(x, lengths, times=t, regression=True))

    def test_threshold_boundary(self):
        result = score([('a', 14, 14), ('b', 15, 15)], 14.96)
        self.assertEqual(result['plos']['n'], 1)
        self.assertEqual(result['plos_ranking']['auroc'], 1.)
        self.assertIsNone(score([('b', 15, 15)], 14.96)['plos_ranking']['auroc'])

    def test_added_stays_stay_in_train(self):
        f = test_audit.InputChecks(); f.setUp()
        seq, rows = add_stays(f.seq, f.rows, np.ones((3, 3)), [40, 41, 42], 'syn')
        data, meta = prepare(seq, rows, 3, fixed_threshold=20)
        self.assertEqual(len(data['train']), 12)
        self.assertEqual(len(data['test']), 9)
        self.assertEqual(meta['threshold_days'], 20)

    def test_end_to_end(self):
        fixture = test_audit.InputChecks(); fixture.setUp(); torch.set_num_threads(1)
        for case in (1, 2, 3):
            data, meta = prepare(fixture.seq, fixture.rows, case)
            for target, loss in [('raw', 'mse'), ('log1p', 'mse'), ('raw', 'poisson')]:
                cfg = dict(DEFAULTS, target=target, loss=loss, epochs=1, patience=1, long_weight=2.0)
                model, epoch, _, _ = fit(data, meta, cfg, 42)
                rows = predict(model, data['test'], cfg)
                self.assertEqual(len(rows), len(data['test']))
                self.assertTrue(all(np.isfinite(p) and p >= 0 for _, _, p in rows))


if __name__ == '__main__':
    unittest.main()
