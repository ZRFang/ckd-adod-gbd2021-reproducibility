import pandas as pd
import matplotlib.pyplot as plt
import seaborn as sns
import matplotlib.colors as mcolors
import os
from pathlib import Path

REPO_ROOT = Path(__file__).resolve().parents[2]
DATA_DIR = REPO_ROOT / "data" / "raw_public" / "gbd"
REPRODUCED_OUTPUTS = REPO_ROOT / "reproduced_outputs"
REPRODUCED_OUTPUTS.mkdir(exist_ok=True)

# ==========================================
# Public repository note: original local working comment translated or removed.
# ==========================================
custom_vibrant_colors = [
    '#3288bd', '#66c2a5', '#abdda4', '#e6f598', '#ffffbf',
    '#fee08b', '#fdae61', '#f46d43', '#d53e4f', '#9e0142'
]
vibrant_rainbow_cmap = mcolors.LinearSegmentedColormap.from_list("VibrantRainbow", custom_vibrant_colors, N=256)


# ==========================================
# Public repository note: original local working comment translated or removed.
# ==========================================
def get_file_path(filename_hint):
    """Resolve an input file from repository-relative locations."""
    candidates = [
        Path(filename_hint),
        DATA_DIR / filename_hint,
        Path(__file__).resolve().parent / filename_hint,
    ]
    for candidate in candidates:
        if candidate.exists():
            print(f"Found input file: {candidate}")
            return str(candidate)
    raise FileNotFoundError(
        f"Cannot find {filename_hint}. Place the file in {DATA_DIR} or pass a repository-relative path."
    )


# ==========================================
# Public repository note: original local working comment translated or removed.
# ==========================================
def plot_final_layout_heatmap(target_filename, disease_name, year):
    csv_file = get_file_path(target_filename)
    if not csv_file: return

    print(f"Generating heatmap: {disease_name} ({year})...")

    try:
        df = pd.read_csv(csv_file)
    except Exception as e:
        print(f"Error reading input CSV: {e}")
        return

    # Public repository note: original local working comment translated or removed.
    df_plot = df[df['year'] == year].copy()
    if df_plot.empty: print(f"Error: no rows found for year {year}"); return

    # Public repository note: original local working comment translated or removed.
    try:
        pivot_df = df_plot.pivot_table(index='rei_name', columns='location_name', values='val')
    except KeyError:
        print("Error: CSV must contain rei_name, location_name, and val columns.")
        return

    # Public repository note: original local working comment translated or removed.
    cols = list(pivot_df.columns)
    if 'Global' in cols:
        cols.remove('Global')
        pivot_df = pivot_df[['Global'] + sorted(cols)]

    # Public repository note: original local working comment translated or removed.
    if 'Global' in pivot_df.columns:
        pivot_df = pivot_df.sort_values(by='Global', ascending=False)

    # ==========================================
    # Public repository note: original local working comment translated or removed.
    # ==========================================
    # Public repository note: original local working comment translated or removed.
    data_out_name = REPRODUCED_OUTPUTS / f"Heatmap_Data_{disease_name}_{year}.csv"

    # Public repository note: original local working comment translated or removed.
    pivot_df.to_csv(data_out_name, encoding='utf-8-sig')
    print(f"Saved heatmap data: {data_out_name}")

    # Public repository note: original local working comment translated or removed.
    # pivot_df.to_excel(f"Heatmap_Data_{disease_name}_{year}.xlsx")
    # ==========================================

    # Public repository note: original local working comment translated or removed.
    plt.figure(figsize=(18, 12))

    sns.heatmap(data=pivot_df,
                cmap=vibrant_rainbow_cmap,
                annot=True,
                fmt=".1f",
                linewidths=0.5, linecolor='white',
                robust=True,
                cbar_kws={'label': 'Age-standardized DALYs per 100,000'})

    plt.title(f'{disease_name} Risk Factors in {year}', fontsize=18, fontweight='bold', pad=20)
    plt.xlabel('');
    plt.ylabel('')

    # Public repository note: original local working comment translated or removed.
    plt.xticks(rotation=90, ha='center', fontsize=11)
    plt.yticks(rotation=0, fontsize=12)

    plt.tight_layout()

    out_name = REPRODUCED_OUTPUTS / f"Heatmap_{disease_name}_{year}_HorizontalY.png"
    plt.savefig(out_name, dpi=300)
    print(f"Saved figure: {out_name}")
    plt.show()


# ==========================================
# Public repository note: original local working comment translated or removed.
# ==========================================
print("\n=== Chronic kidney disease ===")
# Public repository note: original local working comment translated or removed.
plot_final_layout_heatmap('risk_ckd.csv', 'Chronic kidney disease', 1990)
plot_final_layout_heatmap('risk_ckd.csv', 'Chronic kidney disease', 2021)
