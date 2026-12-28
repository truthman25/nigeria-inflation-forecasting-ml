"""
python/forecasting.py
Generates forward direct multi-horizon Python ML forecasts (h = 1, 3, 6, 12)
from the latest complete macroeconomic observation and computes local SHAP
attribution breakdowns explaining each forecast driver.
"""

from pathlib import Path
import numpy as np
import pandas as pd
import shap

from data_processing import load_supervised_dataset
from machine_learning import SEED, fit_and_tune_python_models


def generate_python_live_forecasts(base_dir: Path | str = ".") -> pd.DataFrame:
    base = Path(base_dir)
    fc_dir = base / "results" / "forecasts"
    fc_dir.mkdir(parents=True, exist_ok=True)

    rows = []
    local_shap_rows = []

    for h in [1, 3, 6, 12]:
        df, feature_cols = load_supervised_dataset(horizon=h, experiment="headline", base_dir=base)
        train_df = df.dropna(subset=["Target_Level", "Target_Delta"]).copy()
        origin_row = df.iloc[[-1]].copy()
        if len(train_df) < 40:
            continue

        models = fit_and_tune_python_models(train_df, feature_cols, seed=SEED)
        origin_date = pd.Timestamp(origin_row["Origin_Date"].iloc[0])
        target_date = origin_date + pd.DateOffset(months=h)
        base_lvl = float(origin_row["Base_Level"].iloc[0])

        for m_name, mod in models.items():
            pred_delta = float(mod.predict(origin_row[feature_cols])[0])
            rows.append({
                "Model": m_name,
                "Origin_Date": origin_date.strftime("%Y-%m-%d"),
                "Target_Date": target_date.strftime("%Y-%m-%d"),
                "Horizon": h,
                "Base_Level": round(base_lvl, 3),
                "Predicted_Delta_pp": round(pred_delta, 3),
                "Point_Forecast": round(base_lvl + pred_delta, 3),
            })

        # Local SHAP attribution for XGBoost at the latest origin
        xgb_mod = models["XGBoost (Python)"]
        exp = shap.TreeExplainer(xgb_mod)
        sv = np.asarray(exp.shap_values(origin_row[feature_cols]))[0]
        top_idx = np.argsort(np.abs(sv))[::-1][:10]
        for j in top_idx:
            local_shap_rows.append({
                "Model": "XGBoost (Python)",
                "Horizon": h,
                "Origin_Date": origin_date.strftime("%Y-%m-%d"),
                "Feature": feature_cols[j],
                "Feature_Value": round(float(origin_row[feature_cols[j]].iloc[0]), 4),
                "SHAP_Contribution_pp": round(float(sv[j]), 4),
            })

    fc_df = pd.DataFrame(rows)
    local_df = pd.DataFrame(local_shap_rows)
    fc_df.to_csv(fc_dir / "python_ml_forecasts_pre2025_origin.csv", index=False)
    local_df.to_csv(base / "results" / "tables" / "shap_local_latest_origin.csv", index=False)
    return fc_df


if __name__ == "__main__":
    out = generate_python_live_forecasts(".")
    print("=== Python ML Forward Forecasts ===")
    print(out.to_string(index=False))
