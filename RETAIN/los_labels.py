"""Derive Srishti-compatible completed-day targets from admission timestamps."""
from datetime import datetime
import numpy as np

def completed_los(admission, discharge):
    start=datetime.fromisoformat(admission.replace('Z','+00:00'))
    stop=datetime.fromisoformat(discharge.replace('Z','+00:00'))
    days=(stop-start).days
    if not 0 < days <= 500:
        raise ValueError('Exclude encounter: completed LOS outside (0,500] days')
    return days

def fit_threshold(training_los):
    values=np.asarray(training_los,dtype=float)
    if values.ndim!=1 or not len(values) or not np.isfinite(values).all() or (values<=0).any() or (values>500).any() or not (values==np.floor(values)).all():
        raise ValueError('Expected eligible completed-day training LOS')
    return float(values.mean()+2*values.std(ddof=0))
