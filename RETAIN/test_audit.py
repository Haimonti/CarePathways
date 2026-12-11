import unittest
import numpy as np
from audit import prepare

class InputChecks(unittest.TestCase):
    def setUp(self):
        self.seq={}
        self.rows=[]
        for i,s in enumerate(("train","valid","test")):
            p=str(i); ids=[f"{p}-{j}" for j in range(9)]
            self.seq[p]={"X":np.ones((9,3)),"Y":[2]*8+[30],"hadm_ids":ids}
            for j,v in enumerate(ids):
                date=f"202{2+i}-01-{1+j:02}"
                self.rows.append(dict(subject_id=p,hadm_id=v,split=s,admittime=date,latest_feature_time=date))

    def test_cases_and_history(self):
        for case,counts in [(1,[1,1,1]),(2,[9,1,1]),(3,[9,9,9])]:
            d,_=prepare(self.seq,self.rows,case)
            self.assertEqual([len(v) for v in d.values()],counts)
            self.assertEqual(len(d["train"][-1][1]),9)

    def test_training_only_threshold(self):
        _,a=prepare(self.seq,self.rows,3)
        self.seq["2"]["Y"][-1]=300
        _,b=prepare(self.seq,self.rows,3)
        self.assertEqual(a["threshold_days"],b["threshold_days"])

    def test_patient_overlap(self):
        self.rows[0]["split"]="valid"
        with self.assertRaises(ValueError): prepare(self.seq,self.rows,3)

    def test_future_feature(self):
        self.rows[0]["latest_feature_time"]="2026-01-01"
        with self.assertRaises(ValueError): prepare(self.seq,self.rows,3)

    def test_dates_overlap(self):
        self.rows[-1]["admittime"]=self.rows[-1]["latest_feature_time"]="2022-01-02"
        with self.assertRaises(ValueError): prepare(self.seq,self.rows,3)

    def test_missing_id(self):
        with self.assertRaises(ValueError): prepare(self.seq,self.rows[1:],3)

if __name__=="__main__":
    unittest.main()
