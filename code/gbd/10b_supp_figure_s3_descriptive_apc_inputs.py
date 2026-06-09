from pathlib import Path
import pandas as pd
import matplotlib.pyplot as plt

REPO_ROOT = Path(__file__).resolve().parents[2]
import numpy as np

# ==========================================
# Public repository note: original local working comment translated or removed.
# ==========================================
# Public repository note: original local working comment translated or removed.
filename = REPO_ROOT / "data" / "raw_public" / "gbd" / "CKD_Global_APC_results.xlsx"

print(f"  Excel : {filename} ...")

try:
    # Public repository note: original local working comment translated or removed.
    # Public repository note: original local working comment translated or removed.
    df_drift = pd.read_excel(filename, sheet_name='LocalDrifts')
    df_age = pd.read_excel(filename, sheet_name='LongAge')
    df_period = pd.read_excel(filename, sheet_name='PeriodRR')
    df_cohort = pd.read_excel(filename, sheet_name='CohortRR')

    print(" !.")

except FileNotFoundError:
    print(f"Error: : {filename}")
    print(" Global_Results.xlsx !")
    exit()
except ValueError as e:
    print(f"Error: : {e}")
    print(" Excel : LocalDrifts, LongAge, PeriodRR, CohortRR")
    exit()
except Exception as e:
    print(f"Error: : {e}")
    print("Warning:  'Fill() takes no arguments', Excel !")
    exit()

# ==========================================
# Public repository note: original local working comment translated or removed.
# ==========================================
df_drift.columns = df_drift.columns.str.strip()
df_age.columns = df_age.columns.str.strip()
df_period.columns = df_period.columns.str.strip()
df_cohort.columns = df_cohort.columns.str.strip()

# ==========================================
# Public repository note: original local working comment translated or removed.
# ==========================================
colors = {
    'drift': '#d73027',
    'age': '#4575b4',
    'period': '#1a9850',
    'cohort': '#984ea3',
}

fig, axes = plt.subplots(2, 2, figsize=(14, 10))
plt.subplots_adjust(wspace=0.3, hspace=0.35)


# Public repository note: original local working comment translated or removed.
def plot_apc(ax, df, x_col, y_col, lo_col, hi_col, color, title, xlabel, ylabel, ref_line=None):
    # Public repository note: original local working comment translated or removed.
    x = df[x_col]
    y = df[y_col]
    lower = df[lo_col]
    upper = df[hi_col]

    # Public repository note: original local working comment translated or removed.
    ax.plot(x, y, marker='o', markersize=5, color=color, linewidth=2)
    ax.fill_between(x, lower, upper, color=color, alpha=0.15)

    # Public repository note: original local working comment translated or removed.
    if ref_line is not None:
        ax.axhline(ref_line, linestyle='--', color='gray', alpha=0.7)

    # Public repository note: original local working comment translated or removed.
    ax.set_title(title, fontweight='bold', fontsize=12)
    ax.set_xlabel(xlabel, fontsize=10)
    ax.set_ylabel(ylabel, fontsize=10)
    ax.spines['top'].set_visible(False)
    ax.spines['right'].set_visible(False)
    ax.grid(axis='y', linestyle='--', alpha=0.3)


# ==========================================
# Public repository note: original local working comment translated or removed.
# ==========================================

# (A) Local Drift
plot_apc(
    axes[0, 0], df_drift,
    'Age', 'Percent per Year', 'CILo', 'CIHi',
    colors['drift'],
    'Local Drift (Annual % Change)',
    'Age Group', 'Percentage Change (%)',
    ref_line=0
)

# (B) Age Effect
plot_apc(
    axes[0, 1], df_age,
    'Age', 'Rate', 'CILo', 'CIHi',
    colors['age'],
    'Age Effect (Longitudinal Age Curve)',
    'Age Group', 'DALY Rate (per 100,000)'
)

# (C) Period Effect
plot_apc(
    axes[1, 0], df_period,
    'Period', 'Rate Ratio', 'CILo', 'CIHi',
    colors['period'],
    'Period Effect (Relative Risk)',
    'Period', 'Relative Risk (RR)',
    ref_line=1
)

# (D) Cohort Effect
plot_apc(
    axes[1, 1], df_cohort,
    'Cohort', 'Rate Ratio', 'CILo', 'CIHi',
    colors['cohort'],
    'Cohort Effect (Relative Risk)',
    'Birth Cohort', 'Relative Risk (RR)',
    ref_line=1
)

# Public repository note: original local working comment translated or removed.
outfile = 'Figure6_APC_Global_Excel.png'
plt.savefig(outfile, dpi=300, bbox_inches='tight')
print(f" !: {outfile}")
plt.show()
