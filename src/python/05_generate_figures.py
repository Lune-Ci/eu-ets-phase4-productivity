"""
05_generate_figures.py
Reproduce key empirical visualizations for the EU ETS Phase IV study:
  - Productivity trends (ETS Treated vs. Non-ETS Control)
  - Labor hoarding scissors (Output GVA Index vs. Employment Index)
  - Sectoral heterogeneity forest plot (Protected Steel vs. Exposed Electricity)
  - Short-run decoupling trade-off (Emissions Reduction vs. Productivity)
"""

from pathlib import Path
import pandas as pd
import seaborn as sns
import matplotlib.pyplot as plt
from matplotlib import rcParams
from matplotlib.lines import Line2D

ROOT_DIR = Path(__file__).resolve().parents[2]
DATA_PATH = ROOT_DIR / "data" / "clean_panel_data_v2.csv"
OUTPUT_DIR = ROOT_DIR / "figures"

plt.style.use("seaborn-v0_8-white")
rcParams["font.family"] = "serif"
rcParams["font.serif"] = ["Times New Roman", "DejaVu Serif"]
rcParams["figure.dpi"] = 300
rcParams["axes.spines.top"] = False
rcParams["axes.spines.right"] = False
rcParams["axes.grid"] = False


def load_data() -> pd.DataFrame:
    df = pd.read_csv(DATA_PATH)
    core_vars = ["ln_LP", "Interact", "Energy_Shock_VA", "Carbon_Intensity", "Country", "NACE", "Year"]
    return df.dropna(subset=core_vars).copy()


def plot_productivity_trends(df: pd.DataFrame) -> None:
    plt.figure(figsize=(10, 6))
    df_filtered = df[df["Year"] >= 2010].copy()
    df_filtered["LP_k"] = df_filtered["LP"] / 1000.0
    trend_data = df_filtered.groupby(["Year", "Treated"])["LP_k"].mean().reset_index()

    sns.lineplot(
        data=trend_data, x="Year", y="LP_k", hue="Treated",
        palette={1: "#800000", 0: "#000080"},
        linewidth=2.5, marker="o", markersize=6,
    )
    plt.axvline(x=2021, color="gray", linestyle="--", alpha=0.6)
    plt.text(
        2021, plt.ylim()[0] + 5, "2021 Policy Break", ha="center", va="bottom",
        fontsize=10, fontweight="bold",
        bbox=dict(facecolor="white", alpha=0.8, edgecolor="none"),
    )
    plt.xlabel("Year", fontsize=12)
    plt.ylabel("Labor Productivity (Thousands EUR / Employee)", fontsize=12)
    legend_elements = [
        Line2D([0], [0], color="#800000", lw=2.5, marker="o", label=r"$\mathbf{ETS\ Sectors\ (Treated)}$"),
        Line2D([0], [0], color="#000080", lw=2.5, marker="o", label=r"$\mathbf{Non-ETS\ Sectors\ (Control)}$"),
    ]
    plt.legend(handles=legend_elements, loc="upper left", frameon=False)
    plt.tight_layout()
    plt.savefig(OUTPUT_DIR / "02_productivity_trends.png")
    plt.close()


def plot_labor_hoarding(df: pd.DataFrame) -> None:
    ets_df = df[df["Treated"] == 1].copy()
    annual_means = ets_df.groupby("Year")[["Value_Added", "Employment"]].mean()
    base_year = 2016 if 2016 in annual_means.index else annual_means.index.min()

    annual_means["GVA_Index"] = (annual_means["Value_Added"] / annual_means.loc[base_year, "Value_Added"]) * 100
    annual_means["Emp_Index"] = (annual_means["Employment"] / annual_means.loc[base_year, "Employment"]) * 100
    plot_data = annual_means[annual_means.index >= base_year]

    plt.figure(figsize=(10, 6))
    plt.plot(plot_data.index, plot_data["GVA_Index"], label="Output (GVA Index)", color="#800000", linewidth=3, marker="s", markersize=7)
    plt.plot(plot_data.index, plot_data["Emp_Index"], label="Employment Index", color="#006400", linewidth=3, marker="^", linestyle="--", markersize=7)
    plt.axvline(x=2021, color="gray", linestyle=":", alpha=0.8)
    plt.xlabel("Year", fontsize=12)
    plt.ylabel(f"Index ({base_year} = 100)", fontsize=12)
    plt.ylim(80, 130)
    plt.legend(loc="upper left", fontsize=12, frameon=True, facecolor="white", framealpha=1.0, edgecolor="gray")
    plt.tight_layout()
    plt.savefig(OUTPUT_DIR / "04_labor_hoarding_scissors.png")
    plt.close()


def plot_shield_vs_sword() -> None:
    models = ["Protected Industry\n(Steel, C24)", "Fully Exposed Industry\n(Electricity, D35)"]
    coefs = [0.1927, -0.1772]
    errors = [0.1251, 0.0571]

    plt.figure(figsize=(10, 5))
    for i, (m, c, e) in enumerate(zip(models, coefs, errors)):
        color = "#006400" if c > 0 else "#800000"
        plt.errorbar(c, i, xerr=1.96 * e, fmt="o", color=color, markersize=12, capsize=8, elinewidth=2, capthick=2)
        offset = 0.15 if c > 0 else -0.15
        va = "bottom" if c > 0 else "top"
        plt.text(c, i + offset, f"{c:.4f}", ha="center", va=va, fontsize=12, fontweight="bold", color=color)

    plt.axvline(x=0, color="black", linestyle="-", linewidth=1)
    plt.yticks(range(len(models)), models, fontsize=12)
    plt.xlabel("Estimated Impact on ln(Labor Productivity)", fontsize=12)
    plt.xlim(-0.4, 0.5)
    plt.tight_layout()
    plt.savefig(OUTPUT_DIR / "05_shield_vs_sword_forest.png")
    plt.close()


def plot_decoupling_tradeoff(df: pd.DataFrame) -> None:
    sns.set_style("whitegrid", {"axes.grid": True, "grid.color": ".9", "grid.linestyle": "-"})
    plt.figure(figsize=(10, 6))

    ets_df = df[df["Treated"] == 1].copy()
    decouple = ets_df.groupby("Year")[["Verified_Emissions", "LP"]].mean()
    base_year = 2016
    decouple = decouple.loc[[y for y in decouple.index if y >= base_year]]
    idx = decouple / decouple.loc[base_year] * 100

    plt.plot(idx.index, idx["Verified_Emissions"], label="Emissions Reduction", color="#2ca02c", linewidth=3, marker="o", markersize=8)
    plt.plot(idx.index, idx["LP"], label="Decline in Productivity", color="#1f77b4", linewidth=3, marker="s", linestyle="--", markersize=8)
    plt.axvline(x=2021, color="gray", linestyle=":", linewidth=1.5)
    plt.xlabel("Year", fontsize=12)
    plt.ylabel(f"Index ({base_year} = 100)", fontsize=12)
    plt.legend(loc="lower left", frameon=True, facecolor="white", framealpha=1.0, edgecolor="gray", fontsize=11)
    plt.tight_layout()
    plt.savefig(OUTPUT_DIR / "06_decoupling_tradeoff.png")
    plt.close()


def main() -> None:
    OUTPUT_DIR.mkdir(parents=True, exist_ok=True)
    df = load_data()
    plot_productivity_trends(df)
    plot_labor_hoarding(df)
    plot_shield_vs_sword()
    plot_decoupling_tradeoff(df)
    print(f"All figures generated in {OUTPUT_DIR}")


if __name__ == "__main__":
    main()
