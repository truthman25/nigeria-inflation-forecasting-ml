"""
python/model_evaluation.py
Cross-checks Python and R machine learning evaluation results on the untouched
chronological holdout test set (Jan 2024 - Dec 2024) and computes MAE, RMSE,
MASE, sMAPE, and MAPE metrics consistently.
"""

from pathlib import Path
import numpy as np
import pandas as pd


def compute_metrics(actual: np.ndarray, predicted: np.ndarray, train_series: np.ndarray | None = None) -> dict:
    a = np.asarray(actual, dtype=float)
    p = np.asarray(predicted, dtype=float)
    err = a - p
    mae = float(np.mean(np.abs(err)))
    rmse = float(np.sqrt(np.mean(err ** 2)))
    smape = float(np.mean(200.0 * np.abs(err) / (np.abs(a) + np.abs(p) + 1e-8)))
    mape = float(np.mean(100.0 * np.abs(err) / np.maximum(np.abs(a), 1e-8)))
    mase = np.nan
    if train_series is not None and len(train_series) > 14:
        scale = float(np.mean(np.abs(train_series[12:] - train_series[:-12])))
        if scale > 1e-8:
            mase = mae / scale
    return {
        "MAE": round(mae, 4),
        "RMSE": round(rmse, 4),
        "MASE": round(mase, 4) if np.isfinite(mase) else np.nan,
        "sMAPE": round(smape, 2),
        "MAPE": round(mape, 2),
    }


def summarize_python_predictions(base_dir: Path | str = ".") -> pd.DataFrame:
    base = Path(base_dir)
    pred_path = base / "results" / "tables" / "python_ml_holdout_2024_predictions.csv"
    panel_path = base / "data" / "processed" / "nigeria_macro_monthly_pre2025_base.csv"

    if not pred_path.exists():
        raise FileNotFoundError(f"Predictions file missing: {pred_path}")

    preds = pd.read_csv(pred_path)
    panel = pd.read_csv(panel_path, parse_dates=["Date"])
    train_y = panel[panel["Date"] < pd.Timestamp("2024-01-01")]["headline_inflation"].dropna().values

    rows = []
    for (model, h), grp in preds.groupby(["Model", "Horizon"]):
        m = compute_metrics(grp["Actual"].values, grp["Predicted"].values, train_series=train_y)
        rows.append({"Model": model, "Horizon": int(h), "N_Eval": len(grp), **m})

    out = pd.DataFrame(rows).sort_values(["Horizon", "RMSE"])
    out.to_csv(base / "results" / "tables" / "python_ml_full_metrics.csv", index=False)
    return out


if __name__ == "__main__":
    df = summarize_python_predictions(".")
    print(df.to_string(index=False))
