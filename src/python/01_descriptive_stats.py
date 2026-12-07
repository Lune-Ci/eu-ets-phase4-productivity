"""
01_descriptive_stats.py
Compute Table 1 descriptive statistics and Welch's t-tests (Pre-2021 vs. Post-2021)
for the EU ETS Phase IV industrial productivity balanced panel (N = 3,132).
"""

from pathlib import Path
import pandas as pd
from scipy import stats

ROOT_DIR = Path(__file__).resolve().parents[2]
CLEAN_DATA_PATH = ROOT_DIR / "data" / "clean_panel_data_v2.csv"
OUTPUT_DIR = ROOT_DIR / "results"
DESC_FILE = OUTPUT_DIR / "table1_descriptive_stats_final.txt"


def get_stars(p: float) -> str:
    if p < 0.01:
        return "***"
    if p < 0.05:
        return "**"
    if p < 0.10:
        return "*"
    return ""


def format_val(val: float, var_name: str) -> str:
    if var_name in {"Verified_Emissions", "Value_Added"}:
        return f"{val:,.0f}"
    return f"{val:.4f}"


def main() -> None:
    OUTPUT_DIR.mkdir(parents=True, exist_ok=True)
    df = pd.read_csv(CLEAN_DATA_PATH)

    core_reg_vars = [
        "ln_LP", "Interact", "Energy_Shock_VA",
        "Carbon_Intensity", "Country", "NACE", "Year",
    ]
    df_clean = df.dropna(subset=core_reg_vars).copy()

    vars_to_summarize = [
        "ln_LP", "Energy_Price", "Energy_Shock_VA", "Carbon_Intensity",
        "Verified_Emissions", "Value_Added", "Employment",
    ]

    pre_2021 = df_clean[df_clean["Year"] < 2021]
    post_2021 = df_clean[df_clean["Year"] >= 2021]

    rows = []
    for var in vars_to_summarize:
        if var not in df_clean.columns:
            continue
        m_pre, sd_pre = pre_2021[var].mean(), pre_2021[var].std()
        m_post, sd_post = post_2021[var].mean(), post_2021[var].std()
        t_stat, p_val = stats.ttest_ind(post_2021[var], pre_2021[var], equal_var=False)
        diff = m_post - m_pre
        rows.append({
            "Variable": var,
            "Pre-2021 Mean (SD)": f"{format_val(m_pre, var)} ({format_val(sd_pre, var)})",
            "Post-2021 Mean (SD)": f"{format_val(m_post, var)} ({format_val(sd_post, var)})",
            "Diff (Post-Pre)": f"{format_val(diff, var)}{get_stars(p_val)}",
            "t-stat": f"{t_stat:.2f}",
            "p-val": f"{p_val:.3f}",
        })

    df_desc = pd.DataFrame(rows)
    with open(DESC_FILE, "w", encoding="utf-8") as f:
        f.write("Table 1: Descriptive Statistics with Welch's t-Tests (N = 3,132)\n")
        f.write("=" * 90 + "\n")
        f.write(df_desc.to_string(index=False))
        f.write("\n" + "-" * 90 + "\n")
        f.write(f"Total Clean Observations: {len(df_clean)} (Pre-2021: {len(pre_2021)}, Post-2021: {len(post_2021)})\n")
        f.write("Notes: * p<0.1, ** p<0.05, *** p<0.01.\n")
        f.write("=" * 90 + "\n")

    print(f"Saved descriptive statistics to {DESC_FILE}")


if __name__ == "__main__":
    main()
