"""
python/data_processing.py
Loads the R-generated, strictly zero-leakage supervised macroeconomic datasets
for Nigeria Inflation Forecasting 2.0, verifies chronological monotonicity and
target-date integrity, and provides train/test splitting helpers.
"""

from pathlib import Path
from typing import List, Tuple
import pandas as pd


META_COLS = [
    "Origin_Date",
    "Target_Date",
    "Horizon",
    "Base_Level",
    "Target_Level",
    "Target_Delta",
    "Target_Rebased_2025",
]


def load_supervised_dataset(
    horizon: int = 1,
    experiment: str = "headline",
    base_dir: Path | str = ".",
) -> Tuple[pd.DataFrame, List[str]]:
    """
    Load zero-leakage supervised dataset for horizon h (1, 3, 6, or 12).

    Parameters
    ----------
    horizon : int
        Forecast horizon in months.
    experiment : str
        One of 'headline', 'core', or 'headline_food'.
    base_dir : Path or str
        Repository root path.

    Returns
    -------
    df : pd.DataFrame
        Chronologically sorted DataFrame.
    feature_cols : list of str
        Predictor column names.
    """
    feat_dir = Path(base_dir) / "data" / "processed" / "features"
    fname = f"supervised_{experiment}_h{int(horizon)}.csv"
    fpath = feat_dir / fname
    if not fpath.exists():
        raise FileNotFoundError(
            f"Supervised feature file not found: {fpath}. Run scripts/03_feature_engineering.R first."
        )

    df = pd.read_csv(fpath, parse_dates=["Origin_Date", "Target_Date"])
    df = df.sort_values("Origin_Date").reset_index(drop=True)

    # Assert strict chronological ordering and no backward target leakage
    valid_targets = df.dropna(subset=["Target_Date"])
    if not (valid_targets["Target_Date"] > valid_targets["Origin_Date"]).all():
        raise ValueError("Data leakage check failed: Target_Date must be strictly after Origin_Date.")

    feature_cols = [c for c in df.columns if c not in META_COLS]
    return df, feature_cols


def chronological_train_test_split(
    df: pd.DataFrame,
    test_start_date: str = "2024-01-01",
) -> Tuple[pd.DataFrame, pd.DataFrame]:
    """
    Split supervised rows strictly chronologically so EVERY training row has
    Target_Date < test_start_date (preventing multi-step horizon overlap leakage)
    and test rows have Target_Date >= test_start_date.
    """
    cutoff = pd.Timestamp(test_start_date)
    labeled = df.dropna(subset=["Target_Date", "Target_Level", "Target_Delta"]).copy()
    train_df = labeled[labeled["Target_Date"] < cutoff].reset_index(drop=True)
    test_df = labeled[labeled["Target_Date"] >= cutoff].reset_index(drop=True)
    return train_df, test_df
