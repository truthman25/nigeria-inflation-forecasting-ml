"""
python/machine_learning.py
Python machine learning & SHAP explainability module for Nigeria Inflation
Forecasting 2.0.

Implements:
  - Random Forest (scikit-learn)
  - XGBoost (xgboost)
  - Support Vector Regression (scikit-learn SVR with RBF kernel)
  - Elastic Net (scikit-learn ElasticNet with TimeSeriesSplit)

All hyperparameter tuning and feature scaling occur strictly inside
chronological TimeSeriesSplit folds on the training window (zero leakage).
Computes genuine SHAP values (TreeExplainer for XGBoost & Random Forest,
LinearExplainer for Elastic Net), exports SHAP global importance, per-observation
SHAP matrices, and 1D Partial Dependence profiles to results/tables/ and
publication-grade diagnostic plots to results/figures/ for consumption by the
R Shiny application.
"""

from __future__ import annotations

import warnings
from pathlib import Path
from typing import Dict, List, Tuple

import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
import numpy as np
import pandas as pd
import shap
from sklearn.ensemble import RandomForestRegressor
from sklearn.linear_model import ElasticNet
from sklearn.metrics import mean_absolute_error, root_mean_squared_error
from sklearn.model_selection import GridSearchCV, TimeSeriesSplit
from sklearn.pipeline import Pipeline
from sklearn.preprocessing import StandardScaler
from sklearn.svm import SVR
from xgboost import XGBRegressor

from data_processing import chronological_train_test_split, load_supervised_dataset

warnings.filterwarnings("ignore", category=UserWarning)

SEED = 42


def fit_and_tune_python_models(
    train_df: pd.DataFrame,
    feature_cols: List[str],
    seed: int = SEED,
) -> Dict[str, object]:
    """Fit and tune RF, XGBoost, SVR, and ElasticNet using TimeSeriesSplit CV."""
    X_train = train_df[feature_cols].copy()
    y_train = train_df["Target_Delta"].values

    tscv = TimeSeriesSplit(n_splits=4)
    models: Dict[str, object] = {}

    # 1. Elastic Net (standardized inside pipeline)
    en_pipe = Pipeline([
        ("scaler", StandardScaler()),
        ("model", ElasticNet(max_iter=10000, random_state=seed)),
    ])
    en_grid = GridSearchCV(
        en_pipe,
        param_grid={
            "model__alpha": [0.01, 0.05, 0.1, 0.3, 1.0, 3.0],
            "model__l1_ratio": [0.1, 0.3, 0.5, 0.7, 0.9, 1.0],
        },
        cv=tscv,
        scoring="neg_root_mean_squared_error",
        n_jobs=1,
    )
    en_grid.fit(X_train, y_train)
    models["Elastic Net (Python)"] = en_grid.best_estimator_

    # 2. Random Forest
    rf_grid = GridSearchCV(
        RandomForestRegressor(n_estimators=400, random_state=seed, n_jobs=1),
        param_grid={
            "max_depth": [4, 6, None],
            "min_samples_leaf": [2, 4, 8],
            "max_features": ["sqrt", 0.4],
        },
        cv=tscv,
        scoring="neg_root_mean_squared_error",
        n_jobs=1,
    )
    rf_grid.fit(X_train, y_train)
    models["Random Forest (Python)"] = rf_grid.best_estimator_

    # 3. XGBoost
    xgb_grid = GridSearchCV(
        XGBRegressor(
            objective="reg:squarederror",
            random_state=seed,
            n_jobs=1,
            subsample=0.8,
            colsample_bytree=0.8,
            min_child_weight=3,
        ),
        param_grid={
            "n_estimators": [60, 120],
            "max_depth": [2, 3, 4],
            "learning_rate": [0.03, 0.07],
            "reg_lambda": [1.0, 5.0],
        },
        cv=tscv,
        scoring="neg_root_mean_squared_error",
        n_jobs=1,
    )
    xgb_grid.fit(X_train, y_train)
    models["XGBoost (Python)"] = xgb_grid.best_estimator_

    # 4. Support Vector Regression (RBF)
    svr_pipe = Pipeline([
        ("scaler", StandardScaler()),
        ("model", SVR(kernel="rbf")),
    ])
    svr_grid = GridSearchCV(
        svr_pipe,
        param_grid={
            "model__C": [0.5, 1.0, 3.0, 10.0],
            "model__epsilon": [0.05, 0.1, 0.2],
        },
        cv=tscv,
        scoring="neg_root_mean_squared_error",
        n_jobs=1,
    )
    svr_grid.fit(X_train, y_train)
    models["SVR (Python)"] = svr_grid.best_estimator_

    return models


def compute_shap_artifacts(
    models: Dict[str, object],
    train_df: pd.DataFrame,
    test_df: pd.DataFrame,
    feature_cols: List[str],
    horizon: int,
    tables_dir: Path,
    figures_dir: Path,
) -> Tuple[pd.DataFrame, pd.DataFrame]:
    """
    Compute exact SHAP values for XGBoost (TreeExplainer), Random Forest
    (TreeExplainer), and Elastic Net (LinearExplainer), exporting:
      - Global mean |SHAP| feature importance table
      - Per-observation SHAP long table (for interactive Plotly beeswarm in Shiny)
      - 1D Partial Dependence profiles for top macroeconomic drivers
      - Static publication-ready SHAP bar & beeswarm PNGs
    """
    X_train = train_df[feature_cols]
    X_eval = pd.concat([train_df.tail(24), test_df], axis=0, ignore_index=True)
    X_eval_mat = X_eval[feature_cols]
    eval_dates = X_eval["Origin_Date"].dt.strftime("%Y-%m-%d").values

    global_rows = []
    long_rows = []

    # 1. XGBoost TreeExplainer
    xgb_mod = models["XGBoost (Python)"]
    xgb_exp = shap.TreeExplainer(xgb_mod)
    xgb_sv = np.asarray(xgb_exp.shap_values(X_eval_mat))

    # 2. Random Forest TreeExplainer
    rf_mod = models["Random Forest (Python)"]
    rf_exp = shap.TreeExplainer(rf_mod)
    rf_sv = np.asarray(rf_exp.shap_values(X_eval_mat))

    # 3. Elastic Net LinearExplainer (on standardized space)
    en_pipe = models["Elastic Net (Python)"]
    scaler = en_pipe.named_steps["scaler"]
    en_est = en_pipe.named_steps["model"]
    X_tr_sc = pd.DataFrame(scaler.transform(X_train), columns=feature_cols)
    X_ev_sc = pd.DataFrame(scaler.transform(X_eval_mat), columns=feature_cols)
    en_exp = shap.LinearExplainer(en_est, X_tr_sc)
    en_sv = np.asarray(en_exp.shap_values(X_ev_sc))

    for m_label, sv in [
        ("XGBoost", xgb_sv),
        ("Random Forest", rf_sv),
        ("Elastic Net", en_sv),
    ]:
        mean_abs = np.mean(np.abs(sv), axis=0)
        mean_signed = np.mean(sv, axis=0)
        for j, feat in enumerate(feature_cols):
            global_rows.append({
                "Model": m_label,
                "Horizon": horizon,
                "Feature": feat,
                "Mean_Abs_SHAP": round(float(mean_abs[j]), 5),
                "Mean_Signed_SHAP": round(float(mean_signed[j]), 5),
            })

        # Keep top 15 features for interactive beeswarm CSV size efficiency
        top_idx = np.argsort(mean_abs)[::-1][:15]
        for j in top_idx:
            feat = feature_cols[j]
            f_vals = X_eval_mat[feat].values
            f_std = np.std(f_vals)
            f_norm = (f_vals - np.mean(f_vals)) / (f_std if f_std > 1e-8 else 1.0)
            for i in range(len(eval_dates)):
                long_rows.append({
                    "Model": m_label,
                    "Horizon": horizon,
                    "Origin_Date": eval_dates[i],
                    "Feature": feat,
                    "Feature_Value": round(float(f_vals[i]), 4),
                    "Feature_ZScore": round(float(f_norm[i]), 4),
                    "SHAP_Value": round(float(sv[i, j]), 5),
                })

    global_df = pd.DataFrame(global_rows).sort_values(
        ["Model", "Mean_Abs_SHAP"], ascending=[True, False]
    )
    long_df = pd.DataFrame(long_rows)

    global_df.to_csv(tables_dir / f"shap_global_importance_h{horizon}.csv", index=False)
    long_df.to_csv(tables_dir / f"shap_observations_h{horizon}.csv", index=False)

    # Compute 1D Partial Dependence Profiles for key macroeconomic features (XGBoost & RF)
    pdp_features = [
        c for c in [
            "inf_lag0", "inf_mom_diff1", "fx_yoy_pct", "fx_mom_pct",
            "m2_yoy_pct", "mpr_pct", "real_mpr_proxy", "oil_yoy_pct", "reserves_usd_bn"
        ]
        if c in feature_cols
    ]
    pdp_rows = []
    for m_label, mod in [("XGBoost", xgb_mod), ("Random Forest", rf_mod)]:
        for feat in pdp_features:
            grid_vals = np.linspace(
                np.percentile(X_train[feat], 5),
                np.percentile(X_train[feat], 95),
                25,
            )
            for gv in grid_vals:
                X_tmp = X_train.copy()
                X_tmp[feat] = gv
                avg_pred_delta = float(np.mean(mod.predict(X_tmp)))
                pdp_rows.append({
                    "Model": m_label,
                    "Horizon": horizon,
                    "Feature": feat,
                    "Grid_Value": round(float(gv), 4),
                    "Partial_Dependence_Delta": round(avg_pred_delta, 4),
                })
    pd.DataFrame(pdp_rows).to_csv(tables_dir / f"pdp_profiles_h{horizon}.csv", index=False)

    # Save static high-res SHAP summary bar plot for XGBoost (horizon 1 and 3)
    if horizon in (1, 3):
        top12 = global_df[global_df["Model"] == "XGBoost"].head(12).iloc[::-1]
        fig, ax = plt.subplots(figsize=(8.5, 5.2), dpi=160)
        ax.barh(top12["Feature"], top12["Mean_Abs_SHAP"], color="#0F766E", alpha=0.9)
        ax.set_xlabel("Mean |SHAP Value| (Impact on Horizon Inflation Change, pp)")
        ax.set_title(f"XGBoost Global SHAP Feature Importance (h = {horizon}-Month Horizon)")
        ax.grid(axis="x", linestyle="--", alpha=0.35)
        plt.tight_layout()
        fig.savefig(figures_dir / f"shap_xgboost_bar_h{horizon}.png")
        plt.close(fig)

    return global_df, long_df


def run_python_ml_pipeline(base_dir: Path | str = ".") -> pd.DataFrame:
    """Run full Python ML training, holdout evaluation, and SHAP extraction."""
    base = Path(base_dir)
    tables_dir = base / "results" / "tables"
    figures_dir = base / "results" / "figures"
    tables_dir.mkdir(parents=True, exist_ok=True)
    figures_dir.mkdir(parents=True, exist_ok=True)

    eval_rows = []
    pred_rows = []

    for h in [1, 3, 6, 12]:
        df, feature_cols = load_supervised_dataset(horizon=h, experiment="headline", base_dir=base)
        train_df, test_df = chronological_train_test_split(df, test_start_date="2024-01-01")
        if len(train_df) < 40 or len(test_df) < 3:
            continue

        models = fit_and_tune_python_models(train_df, feature_cols, seed=SEED)

        X_test = test_df[feature_cols]
        y_actual = test_df["Target_Level"].values
        base_lvl = test_df["Base_Level"].values

        for m_name, mod in models.items():
            pred_delta = mod.predict(X_test)
            pred_lvl = base_lvl + pred_delta
            mae = float(mean_absolute_error(y_actual, pred_lvl))
            rmse = float(root_mean_squared_error(y_actual, pred_lvl))
            smape = float(np.mean(200.0 * np.abs(y_actual - pred_lvl) / (np.abs(y_actual) + np.abs(pred_lvl) + 1e-8)))

            eval_rows.append({
                "Model": m_name,
                "Horizon": h,
                "N_Test": len(y_actual),
                "MAE": round(mae, 4),
                "RMSE": round(rmse, 4),
                "sMAPE": round(smape, 2),
            })

            for i in range(len(test_df)):
                pred_rows.append({
                    "Model": m_name,
                    "Horizon": h,
                    "Origin_Date": test_df["Origin_Date"].iloc[i].strftime("%Y-%m-%d"),
                    "Target_Date": test_df["Target_Date"].iloc[i].strftime("%Y-%m-%d"),
                    "Actual": round(float(y_actual[i]), 4),
                    "Predicted": round(float(pred_lvl[i]), 4),
                })

        compute_shap_artifacts(models, train_df, test_df, feature_cols, h, tables_dir, figures_dir)

    eval_df = pd.DataFrame(eval_rows).sort_values(["Horizon", "RMSE"])
    pred_df = pd.DataFrame(pred_rows)
    eval_df.to_csv(tables_dir / "python_ml_holdout_2024_metrics.csv", index=False)
    pred_df.to_csv(tables_dir / "python_ml_holdout_2024_predictions.csv", index=False)
    return eval_df


if __name__ == "__main__":
    res = run_python_ml_pipeline(".")
    print("=== Python ML Holdout Evaluation (2024 Test Year) ===")
    print(res.to_string(index=False))
