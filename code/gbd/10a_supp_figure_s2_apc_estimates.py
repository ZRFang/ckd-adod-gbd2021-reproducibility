from pathlib import Path
import pandas as pd
import matplotlib.pyplot as plt

REPO_ROOT = Path(__file__).resolve().parents[2]
import seaborn as sns
import numpy as np

# ==========================================
# Public repository note: original local working comment translated or removed.
# ==========================================
file_daly = REPO_ROOT / "data" / "raw_public" / "gbd" / "apc_daly.csv"
file_pop = REPO_ROOT / "data" / "raw_public" / "gbd" / "apc_population.csv"
target_cause = "Alzheimer's disease and other dementias"  # Public repository note: local working comment removed.
location = 'Global'  # Public repository note: local working comment removed.

# ==========================================
# Public repository note: original local working comment translated or removed.
# ==========================================
try:
    df_daly = pd.read_csv(file_daly)
    df_pop = pd.read_csv(file_pop)
except FileNotFoundError:
    print("Error:  apc_daly.csv  apc_pop.csv,!")
    exit()

# Public repository note: original local working comment translated or removed.
daly = df_daly[(df_daly['location_name'] == location) &
               (df_daly['cause_name'] == target_cause) &
               (df_daly['sex_name'] == 'Both')].copy()

pop = df_pop[(df_pop['location_name'] == location) &
             (df_pop['sex_name'] == 'Both')].copy()

# Public repository note: original local working comment translated or removed.
df = pd.merge(daly, pop, on=['location_name', 'year', 'age_name'], suffixes=('_daly', '_pop'))
df['rate'] = df['val_daly'] / df['val_pop'] * 100000

# Public repository note: original local working comment translated or removed.
df['age_start'] = df['age_name'].str.extract(r'(\d+)').astype(float)
df = df.sort_values(['year', 'age_start'])

# Public repository note: original local working comment translated or removed.
# Public repository note: original local working comment translated or removed.
df['cohort'] = df['year'] - (df['age_start'] + 2.5)

# ==========================================
# Public repository note: original local working comment translated or removed.
# ==========================================
fig, axes = plt.subplots(1, 2, figsize=(16, 7))

# Public repository note: original local working comment translated or removed.
# Public repository note: original local working comment translated or removed.
selected_years = [1996, 2001, 2006, 2011, 2026, 2021]
# Public repository note: original local working comment translated or removed.

# Public repository note: original local working comment translated or removed.
df_period = df[df['year'].isin(selected_years)].copy()

sns.lineplot(data=df_period, x='age_name', y='rate', hue='year',
             palette='viridis', marker='o', linewidth=2, ax=axes[0])

axes[0].set_title(f' Age-specific DALY Rates by Period\n({target_cause})', fontweight='bold')
axes[0].set_xlabel('Age Group')
axes[0].set_ylabel('DALYs per 100,000')
axes[0].tick_params(axis='x', rotation=45)  # Public repository note: local working comment removed.
axes[0].grid(axis='y', linestyle='--', alpha=0.3)

# Public repository note: original local working comment translated or removed.
# Public repository note: original local working comment translated or removed.
# Public repository note: original local working comment translated or removed.
# Public repository note: original local working comment translated or removed.
selected_starts = [40, 50, 60, 70, 80, 90]

df_cohort = df[df['age_start'].isin(selected_starts)].copy()

# Public repository note: original local working comment translated or removed.
print(f": {len(df_cohort)}")
if len(df_cohort) == 0:
    print("Warning: :! age_name .")
    print(":", df['age_name'].unique())
# Public repository note: original local working comment translated or removed.


sns.lineplot(data=df_cohort, x='cohort', y='rate', hue='age_name',
             palette='magma', marker='s', linewidth=2, ax=axes[1])

axes[1].set_title(f' Cohort-specific DALY Rates by Age\n({target_cause})', fontweight='bold')
axes[1].set_xlabel('Birth Cohort (Year of Birth)')
axes[1].set_ylabel('DALYs per 100,000')
axes[1].grid(axis='y', linestyle='--', alpha=0.3)

# Public repository note: original local working comment translated or removed.
plt.tight_layout()
plt.savefig('Figure_Descriptive_Trends.png', dpi=300)
print(" :Figure_Descriptive_Trends.png")
plt.show()
