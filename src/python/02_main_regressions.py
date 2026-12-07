"""
02_main_regressions.py
Multi-way fixed effects Difference-in-Differences (DiD) regressions isolating
EU ETS Phase IV (2021–2023) compliance costs from the 2022 European energy shock,
including sectoral heterogeneity (Steel, Electricity, Cement, Refineries),
non-ETS placebo test (Transport Equipment C30), and Kronmal ratio-bias robustness check.
"""

from pathlib import Path
import pandas as pd
import statsmodels.formula.api as smf

ROOT_DIR = Path(__file__).resolve().parents[2]
CLEAN_CSV = ROOT_DIR / "data" / "clean_panel_data_v2.csv"
OUTPUT_DIR = ROOT_DIR / "results"
REPORT_FILE = OUTPUT_DIR / "full_regression_suite_report_v2.txt"


def run_reg(df: pd.DataFrame, formula: str, cluster_var: str = "NACE"):
    vars_in_formula = [v.strip() for v in formula.replace("~", "+").split("+")]
    clean_vars = [
        v[v.find("(") + 1 : v.find(")")] if "C(" in v else v
        for v in vars_in_formula
    ]
    df_sub = df.dropna(subset=[v for v in clean_vars if v in df.columns]).copy()
    if len(df_sub) < 10:
        return None

    model = smf.ols(formula=formula, data=df_sub)
    try:
        if cluster_var in df_sub.columns and df_sub[cluster_var].nunique() > 1:
            return model.fit(cov_type="cluster", cov_kwds={"groups": df_sub[cluster_var]})
        return model.fit(cov_type="HC1")
    except Exception:
        return model.fit(cov_type="HC1")


def fmt_coef(results, var_name: str) -> str:
    if results is None or var_name not in results.params:
        return "—"
    coef = results.params[var_name]
    se = results.bse[var_name]
    pval = results.pvalues[var_name]
    stars = "***" if pval < 0.01 else ("**" if pval < 0.05 else ("*" if pval < 0.10 else ""))
    return f"{coef:.4f}{stars} ({se:.4f})"


def main() -> None:
    OUTPUT_DIR.mkdir(parents=True, exist_ok=True)
    df = pd.read_csv(CLEAN_CSV)

    models = {
        "Baseline (Full FE)": "ln_LP ~ Interact + Energy_Shock_VA + Carbon_Intensity + C(NACE) + C(Country) + C(Year)",
        "No Year FE": "ln_LP ~ Interact + Energy_Shock_VA + Carbon_Intensity + C(NACE) + C(Country)",
        "Steel (C24)": "ln_LP ~ Interact + Energy_Shock_VA + Carbon_Intensity + C(Country) + C(Year)",
        "Electricity (D35)": "ln_LP ~ Interact + C(Country) + C(Year)",
        "Cement (C23)": "ln_LP ~ Interact + Energy_Shock_VA + Carbon_Intensity + C(Country) + C(Year)",
        "Refineries (C19)": "ln_LP ~ Interact + Energy_Shock_VA + Carbon_Intensity + C(Country) + C(Year)",
        "Transport Placebo (C30)": "ln_LP ~ Post2021 + C(Country) + C(Year)",
        "Robustness (Emp Base)": "ln_LP ~ Interact + Energy_Shock_Emp + Carbon_Intensity + C(NACE) + C(Country) + C(Year)",
    }

    sector_filters = {
        "Steel (C24)": "C24",
        "Electricity (D35)": "D35",
        "Cement (C23)": "C23",
        "Refineries (C19)": "C19",
        "Transport Placebo (C30)": "C30",
    }

    results_objs = {}
    for name, formula in models.items():
        if name in sector_filters:
            sub_df = df[df["NACE"] == sector_filters[name]].copy()
            c_var = "Country"
        else:
            sub_df = df.copy()
            c_var = "NACE"
        results_objs[name] = run_reg(sub_df, formula, cluster_var=c_var)

    with open(REPORT_FILE, "w", encoding="utf-8") as f:
        f.write("EU ETS Phase IV Industrial Productivity — Full Regression Suite\n")
        f.write("=" * 95 + "\n\n")
        for name, res in results_objs.items():
            f.write(f"--- {name} ---\n")
            if res is None:
                f.write("Model estimation skipped (insufficient observations).\n\n")
                continue
            f.write(f"Observations: {int(res.nobs)} | R-squared: {res.rsquared:.4f} | Adj. R-squared: {res.rsquared_adj:.4f}\n")
            for v in ["Interact", "Post2021", "Energy_Shock_VA", "Energy_Shock_Emp", "Carbon_Intensity"]:
                if v in res.params:
                    f.write(f"  {v:<25}: {fmt_coef(res, v)}\n")
            f.write("\n")

    print(f"Saved regression report to {REPORT_FILE}")


if __name__ == "__main__":
    main()
