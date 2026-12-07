"""
03_rd_mechanism_and_bias.py
Auxiliary mechanism analysis on R&D intensity (crowding-out test),
denominator-effect decomposition (ln(R&D) vs. ln(Value Added)),
and missing-data survivor-bias diagnostics.
"""

from pathlib import Path
import numpy as np
import pandas as pd
import statsmodels.formula.api as smf
from scipy.stats import ttest_ind

ROOT_DIR = Path(__file__).resolve().parents[2]
CLEAN_CSV = ROOT_DIR / "data" / "clean_panel_data_v2.csv"
OUTPUT_DIR = ROOT_DIR / "results"
OUT_FILE = OUTPUT_DIR / "rd_robustness_check.txt"


def main() -> None:
    OUTPUT_DIR.mkdir(parents=True, exist_ok=True)
    df = pd.read_csv(CLEAN_CSV)

    # Filter to core regression sample
    core_vars = ["ln_LP", "Interact", "Energy_Shock_VA", "Carbon_Intensity", "Country", "NACE", "Year"]
    df = df.dropna(subset=core_vars).copy()

    # Construct R&D Intensity and log components
    df["RD_Intensity"] = np.where(df["Value_Added"] > 0, df["RD_Exp"] / df["Value_Added"], np.nan)
    df.replace([np.inf, -np.inf], np.nan, inplace=True)
    df["ln_RD_Exp"] = np.log1p(df["RD_Exp"].clip(lower=0))
    df["ln_Value_Added"] = np.where(df["Value_Added"] > 0, np.log(df["Value_Added"]), np.nan)

    # Winsorize R&D Intensity at 1% / 99%
    valid_rd = df["RD_Intensity"].dropna()
    low, high = valid_rd.quantile(0.01), valid_rd.quantile(0.99)
    df["RD_Intensity_Winsor"] = df["RD_Intensity"].clip(lower=low, upper=high)

    def run_fe(dep_var: str, use_fe: bool = True):
        fe_part = " + C(NACE) + C(Country) + C(Year)" if use_fe else ""
        formula = f"{dep_var} ~ Energy_Shock_VA + Interact + Carbon_Intensity{fe_part}"
        sub = df.dropna(subset=[dep_var, "Energy_Shock_VA", "Interact", "Carbon_Intensity", "NACE", "Country", "Year"])
        return smf.ols(formula, data=sub).fit(cov_type="cluster", cov_kwds={"groups": sub["NACE"]})

    m_ols = run_fe("RD_Intensity_Winsor", use_fe=False)
    m_fe = run_fe("RD_Intensity_Winsor", use_fe=True)
    m_rd_abs = run_fe("ln_RD_Exp", use_fe=True)
    m_va = run_fe("ln_Value_Added", use_fe=True)

    # Survivor bias diagnostic: compare reporting vs. missing R&D observations
    df["Missing_RD"] = df["RD_Intensity"].isna().astype(int)
    va_present = df.loc[df["Missing_RD"] == 0, "Value_Added"].dropna()
    va_missing = df.loc[df["Missing_RD"] == 1, "Value_Added"].dropna()
    t_stat, p_val = ttest_ind(va_present, va_missing, equal_var=False)

    with open(OUT_FILE, "w", encoding="utf-8") as f:
        f.write("R&D Mechanism, Denominator Paradox, and Survivor-Bias Diagnostics\n")
        f.write("=" * 75 + "\n\n")
        for label, m in [
            ("R&D Intensity (Pooled OLS, No FE)", m_ols),
            ("R&D Intensity (Multi-way FE)", m_fe),
            ("Numerator: ln(1 + R&D Exp) (Multi-way FE)", m_rd_abs),
            ("Denominator: ln(Value Added) (Multi-way FE)", m_va),
        ]:
            f.write(f"--- {label} ---\n")
            f.write(f"Obs: {int(m.nobs)} | R-squared: {m.rsquared:.4f}\n")
            f.write(f"Energy_Shock_VA: {m.params['Energy_Shock_VA']:.6f} (SE={m.bse['Energy_Shock_VA']:.6f}, p={m.pvalues['Energy_Shock_VA']:.4f})\n\n")

        f.write("--- Survivor Bias Diagnostic (Value Added: Reporting vs. Missing R&D) ---\n")
        f.write(f"Reporting R&D (N={len(va_present)}): Mean Value Added = {va_present.mean():,.2f}\n")
        f.write(f"Missing R&D   (N={len(va_missing)}): Mean Value Added = {va_missing.mean():,.2f}\n")
        f.write(f"Welch t-test: t = {t_stat:.3f}, p = {p_val:.4e}\n")

    print(f"Saved R&D diagnostics to {OUT_FILE}")


if __name__ == "__main__":
    main()
