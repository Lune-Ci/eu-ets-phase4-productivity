"""
04_spatial_exposure_map.py
Generate high-resolution EU-27 spatial choropleth map visualizing industrial
economic exposure to EU ETS carbon costs (ETS share of sectoral Gross Value Added).
"""

from pathlib import Path
import pandas as pd
import geopandas as gpd
import matplotlib.pyplot as plt
from matplotlib import rcParams
from matplotlib.patches import Patch

ROOT_DIR = Path(__file__).resolve().parents[2]
DATA_PATH = ROOT_DIR / "data" / "clean_panel_data_v2.csv"
GEOJSON_PATH = ROOT_DIR / "data" / "countries.geo.json"
OUTPUT_PATH = ROOT_DIR / "figures" / "01_eu27_ets_exposure_map.png"

ISO2_TO_ISO3 = {
    "AT": "AUT", "BE": "BEL", "BG": "BGR", "CY": "CYP", "CZ": "CZE",
    "DE": "DEU", "DK": "DNK", "EE": "EST", "EL": "GRC", "ES": "ESP",
    "FI": "FIN", "FR": "FRA", "HR": "HRV", "HU": "HUN", "IE": "IRL",
    "IT": "ITA", "LT": "LTU", "LU": "LUX", "LV": "LVA", "MT": "MLT",
    "NL": "NLD", "PL": "POL", "PT": "PRT", "RO": "ROU", "SE": "SWE",
    "SI": "SVN", "SK": "SVK",
}


def main() -> None:
    OUTPUT_PATH.parent.mkdir(parents=True, exist_ok=True)
    rcParams["font.family"] = "serif"
    rcParams["font.serif"] = ["Times New Roman", "DejaVu Serif"]

    clean_df = pd.read_csv(DATA_PATH)
    core_vars = ["ln_LP", "Interact", "Energy_Shock_VA", "Carbon_Intensity", "Country", "NACE", "Year"]
    df = clean_df.dropna(subset=core_vars).copy()

    country_va = df.groupby(["Country", "Treated"])["Value_Added"].sum().unstack(fill_value=0)
    country_va["Total_Sample_VA"] = country_va[0] + country_va[1]
    country_va["ETS_Share"] = country_va[1] / country_va["Total_Sample_VA"]
    country_va = country_va.reset_index()
    country_va["id"] = country_va["Country"].map(ISO2_TO_ISO3)

    world = gpd.read_file(GEOJSON_PATH)
    europe_data = world.merge(country_va, on="id", how="left")

    fig, ax = plt.subplots(1, 1, figsize=(12, 10))
    world.plot(ax=ax, color="#f0f0f0", edgecolor="#d0d0d0", linewidth=0.4)

    plot_data = europe_data.dropna(subset=["ETS_Share"]).copy()
    plot_data.plot(
        column="ETS_Share",
        ax=ax,
        legend=True,
        legend_kwds={
            "label": "ETS GVA Share (EU-27 Industrial Sample)",
            "orientation": "vertical",
            "shrink": 0.6,
            "pad": 0.02,
        },
        cmap="YlGnBu",
        edgecolor="black",
        linewidth=0.6,
        vmin=0.1,
        vmax=0.5,
    )

    ax.set_xlim(-12, 35)
    ax.set_ylim(34, 72)
    ax.axis("off")

    legend_elements = [Patch(facecolor="#f0f0f0", edgecolor="#d0d0d0", label="Non-EU / No Data")]
    ax.legend(handles=legend_elements, loc="lower right", bbox_to_anchor=(1.0, 0.05), frameon=False)

    plt.tight_layout()
    plt.savefig(OUTPUT_PATH, dpi=300, bbox_inches="tight")
    plt.close()
    print(f"Saved EU-27 spatial exposure map to {OUTPUT_PATH}")


if __name__ == "__main__":
    main()
