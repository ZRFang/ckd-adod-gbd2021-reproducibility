# Figure 3A/B - absolute DALY counts by age group, calendar year, and SDI region
# This version is consistent with the manuscript caption if panels A/B are described as
# "absolute DALY counts" rather than age-specific DALY rates.

from pathlib import Path

REPO_ROOT = Path(__file__).resolve().parents[2]
REPRODUCED_OUTPUTS = REPO_ROOT / "reproduced_outputs"
REPRODUCED_OUTPUTS.mkdir(exist_ok=True)
import pandas as pd
import numpy as np
import matplotlib.pyplot as plt
from matplotlib.colors import Normalize

# ==============================================================================
# 1. User settings
# ==============================================================================
INPUT_FILE = REPO_ROOT / "data" / "raw_public" / "gbd" / "figure3_input_heatmap.csv"
OUTPUT_PREFIX = str(REPRODUCED_OUTPUTS / "Figure3AB_absolute_DALY_counts")

CAUSES = [
    ("Chronic kidney disease", "A. Chronic Kidney Disease"),
    ("Alzheimer's disease and other dementias", "B. Alzheimer's Disease and Other Dementias"),
]

SDI_ORDER = ["High SDI", "High-middle SDI", "Middle SDI", "Low-middle SDI", "Low SDI"]
AGE_ORDER = [
    "40-44 years", "45-49 years", "50-54 years", "55-59 years",
    "60-64 years", "65-69 years", "70-74 years", "75-79 years",
    "80-84 years", "85-89 years", "90-94 years", "95+ years",
]
YEAR_TICKS = [1990, 2000, 2010, 2020]

# Set to True if you want to compress the dynamic range for visual display.
# If True, the colorbar represents log10(DALYs + 1), not raw absolute DALYs.
USE_LOG10_SCALE = False

# ==============================================================================
# 2. Load and validate data
# ==============================================================================
if not INPUT_FILE.exists():
    raise FileNotFoundError(f"Cannot find {INPUT_FILE.resolve()}. Please edit INPUT_FILE in the script.")

df = pd.read_csv(INPUT_FILE)
required_cols = {
    "location_name", "cause_name", "measure_name", "metric_name", "sex_name",
    "age_name", "year", "val"
}
missing = required_cols - set(df.columns)
if missing:
    raise ValueError(f"Missing required columns: {sorted(missing)}")

# Important: use metric_name == 'Number' for absolute DALY counts.
base = df[
    (df["location_name"].isin(SDI_ORDER))
    & (df["cause_name"].isin([c[0] for c in CAUSES]))
    & (df["measure_name"].str.contains("DALY", case=False, na=False))
    & (df["metric_name"] == "Number")
    & (df["sex_name"] == "Both")
    & (df["age_name"].isin(AGE_ORDER))
].copy()

if base.empty:
    raise ValueError(
        "No rows matched the filter. Check cause_name, age_name, sex_name, and metric_name in input_heatmap.csv."
    )

expected_n = len(CAUSES) * len(SDI_ORDER) * len(AGE_ORDER) * df["year"].nunique()
print(f"Filtered rows: {len(base)}")
print("Metric used for Figure 3A/B: Number = absolute DALY counts")
print("Available years:", int(base["year"].min()), "to", int(base["year"].max()))
print("Causes:", base["cause_name"].unique().tolist())
print("Locations:", base["location_name"].unique().tolist())

# Convert to units shown on the colorbar.
if USE_LOG10_SCALE:
    base["plot_value"] = np.log10(base["val"] + 1.0)
    colorbar_label = "log10(DALYs + 1)"
else:
    base["plot_value"] = base["val"] / 1_000_000.0
    colorbar_label = "DALYs (millions)"

# ==============================================================================
# 3. Plot: 2 rows, 5 SDI columns. One colorbar per disease row.
# ==============================================================================
plt.rcParams["font.family"] = "sans-serif"
plt.rcParams["font.sans-serif"] = ["Arial", "DejaVu Sans"]
plt.rcParams["pdf.fonttype"] = 42
plt.rcParams["ps.fonttype"] = 42

fig, axes = plt.subplots(nrows=2, ncols=5, figsize=(20, 8.5), sharex=True, sharey=False)
plt.subplots_adjust(wspace=0.05, hspace=0.35, right=0.91)

cmap = "Spectral_r"
all_years = sorted(base["year"].unique().tolist())

for row_idx, (cause, row_title) in enumerate(CAUSES):
    row_data = base[base["cause_name"] == cause]
    vmin = row_data["plot_value"].min()
    vmax = row_data["plot_value"].max()
    norm = Normalize(vmin=vmin, vmax=vmax)

    for col_idx, sdi in enumerate(SDI_ORDER):
        ax = axes[row_idx, col_idx]
        data_subset = row_data[row_data["location_name"] == sdi]
        heatmap_data = data_subset.pivot(index="age_name", columns="year", values="plot_value")
        heatmap_data = heatmap_data.reindex(index=AGE_ORDER, columns=all_years)

        im = ax.imshow(
            heatmap_data.values,
            aspect="auto",
            interpolation="nearest",
            cmap=cmap,
            norm=norm,
            origin="upper",
        )

        if row_idx == 0:
            ax.set_title(sdi, fontsize=12, fontweight="bold", pad=8)

        if col_idx == 0:
            ax.set_yticks(range(len(AGE_ORDER)))
            ax.set_yticklabels(AGE_ORDER, fontsize=8)
            ax.tick_params(axis="y", labelleft=True)
            ax.set_ylabel("Age group", fontsize=10)
        else:
            ax.set_yticks(range(len(AGE_ORDER)))
            ax.set_yticklabels([])
            ax.tick_params(axis="y", length=0, labelleft=False)

        tick_positions = [all_years.index(y) for y in YEAR_TICKS if y in all_years]
        tick_labels = [str(y) for y in YEAR_TICKS if y in all_years]
        ax.set_xticks(tick_positions)
        ax.set_xticklabels(tick_labels, rotation=0, fontsize=8)
        if row_idx == 1:
            ax.set_xlabel("Year", fontsize=10)

        # Thin panel border
        for spine in ax.spines.values():
            spine.set_visible(True)
            spine.set_linewidth(0.4)

    # Row label and row-specific colorbar
    axes[row_idx, 0].text(
        -0.24, 1.08, row_title.split(".")[0], transform=axes[row_idx, 0].transAxes,
        fontsize=22, fontweight="bold", va="bottom", ha="left"
    )
    axes[row_idx, 0].text(
        0.0, 1.08, row_title.split(". ", 1)[1], transform=axes[row_idx, 0].transAxes,
        fontsize=12, fontweight="bold", va="bottom", ha="left"
    )

    cbar_ax = fig.add_axes([0.925, 0.56 if row_idx == 0 else 0.13, 0.012, 0.30])
    cb = fig.colorbar(im, cax=cbar_ax)
    cb.set_label(colorbar_label, fontsize=10)
    cb.ax.tick_params(labelsize=8)

# ==============================================================================
# 4. Save
# ==============================================================================
for ext in ["png", "pdf", "tif"]:
    out = f"{OUTPUT_PREFIX}.{ext}"
    plt.savefig(out, dpi=300, bbox_inches="tight")
    print(f"Saved: {out}")

# Export the exact plotting data for audit/reproducibility.
base.to_csv(f"{OUTPUT_PREFIX}_plot_data.csv", index=False)
print(f"Saved: {OUTPUT_PREFIX}_plot_data.csv")
plt.show()
