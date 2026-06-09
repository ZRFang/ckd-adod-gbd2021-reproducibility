from pathlib import Path
import pandas as pd
import matplotlib.pyplot as plt
import matplotlib.lines as mlines

REPO_ROOT = Path(__file__).resolve().parents[2]
INPUT_RATE_CSV = REPO_ROOT / "data" / "raw_public" / "gbd" / "figure3_input_rate.csv"

# ==========================================
# Public repository note: original local working comment translated or removed.
# ==========================================
filename = INPUT_RATE_CSV
target_cause = "Chronic kidney disease"
# target_cause = "Alzheimer's disease and other dementias"

# Public repository note: original local working comment translated or removed.
sdi_colors = {
    'High SDI': '#d73027',
    'High-middle SDI': '#fc8d59',
    'Middle SDI': '#fee08b',
    'Low-middle SDI': '#91bfdb',
    'Low SDI': '#4575b4',
}
sdi_order = list(sdi_colors.keys())

# ==========================================
# Public repository note: original local working comment translated or removed.
# ==========================================
try:
    df = pd.read_csv(filename)
except FileNotFoundError:
    print(f"File not found: {filename}")
    exit()

# Public repository note: original local working comment translated or removed.
df_plot = df[
    (df['location_name'].isin(sdi_order)) &
    (df['cause_name'] == target_cause) &
    (df['metric_name'] == 'Rate') &
    (df['sex_name'].isin(['Both', 'Female', 'Male'])) &
    (df['measure_name'].str.contains('DALY'))
    ].copy()

# Public repository note: original local working comment translated or removed.
# Public repository note: original local working comment translated or removed.
if 'Age-standardized' in df_plot['age_name'].values:
    df_plot = df_plot[df_plot['age_name'] == 'Age-standardized']
    print(" Age-standardized ,.")
else:
    # Public repository note: original local working comment translated or removed.
    if 'All ages' in df_plot['age_name'].values:
        df_plot = df_plot[df_plot['age_name'] == 'All ages']
    else:
        print("Warning: : 'Age-standardized' !")
        print(", GHDx  Age-standardized .")

# ==========================================
# Public repository note: original local working comment translated or removed.
# ==========================================
fig, axes = plt.subplots(1, 3, figsize=(18, 6), sharey=True)
plt.subplots_adjust(wspace=0.1, bottom=0.25)

panels = [
    {'sex': 'Both', 'ax': axes[0], 'title': 'Both Sexes'},
    {'sex': 'Female', 'ax': axes[1], 'title': 'Female'},
    {'sex': 'Male', 'ax': axes[2], 'title': 'Male'}
]

for panel in panels:
    sex = panel['sex']
    ax = panel['ax']

    data_sex = df_plot[df_plot['sex_name'] == sex]

    for sdi in sdi_order:
        subset = data_sex[data_sex['location_name'] == sdi].sort_values('year')
        if len(subset) == 0: continue

        # Public repository note: original local working comment translated or removed.
        ax.plot(
            subset['year'], subset['val'],
            color=sdi_colors[sdi],
            linewidth=1.5,  # Public repository note: local working comment removed.
            marker='o',  # Public repository note: local working comment removed.
            markersize=5,  # Public repository note: local working comment removed.
            markeredgecolor='white',  # Public repository note: local working comment removed.
            markeredgewidth=0.5,
            alpha=0.9,
            label=sdi if sex == 'Both' else ""
        )

        # Public repository note: original local working comment translated or removed.
        # ax.fill_between(subset['year'], subset['lower'], subset['upper'], color=sdi_colors[sdi], alpha=0.1)

    # Public repository note: original local working comment translated or removed.
    ax.set_title(panel['title'], fontsize=14, fontweight='bold', pad=15)
    ax.set_xticks([1990, 2000, 2010, 2020])
    ax.set_xticklabels(['1990', '2000', '2010', '2020'], fontsize=11)

    if sex == 'Both':
        ax.set_ylabel('Age-standardized DALY Rate (per 100k)', fontsize=12)
    else:
        ax.set_ylabel('')
        ax.tick_params(axis='y', length=0)

    ax.spines['top'].set_visible(False)
    ax.spines['right'].set_visible(False)
    ax.grid(axis='y', linestyle='--', alpha=0.3)

# ==========================================
# Public repository note: original local working comment translated or removed.
# ==========================================
# Public repository note: original local working comment translated or removed.
legend_handles = [
    mlines.Line2D([], [], color=sdi_colors[s], marker='o', markersize=8, label=s, linewidth=2, markeredgecolor='white')
    for s in sdi_order]

fig.legend(
    handles=legend_handles,
    loc='lower center',
    bbox_to_anchor=(0.5, 0.05),
    ncol=5,
    frameon=False,
    fontsize=12
)

plt.savefig('Figure_Sex_Trends_AllPoints.png', dpi=300, bbox_inches='tight')
print("!")
plt.show()
