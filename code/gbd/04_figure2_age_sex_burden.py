#!/usr/bin/env python3
# -*- coding: utf-8 -*-
"""
Redraw Figure 2: age- and sex-specific DALY numbers and rates for CKD and ADOD.

Required GBD data:
  measure_name: DALYs (Disability-Adjusted Life Years)
  metric_name: Number and Rate
  location_name: Global
  sex_name: Male, Female  [Both is optional, used only for validation]
  age_name: 40-44 years ... 95+ years
  year: 1990, 2021
  cause_name: Chronic kidney disease; Alzheimer's disease and other dementias

Usage examples:
  python Figure2_redraw_from_GBD.py --input ./gbd_figure2_raw.csv --outdir ./Figure2_output
  python Figure2_redraw_from_GBD.py --input ./raw_gbd_csv_folder --outdir ./Figure2_output --number-scale millions

Outputs:
  Figure2_redrawn.png/pdf/tif
  Figure2_clean_plot_data.csv
  Figure2_peak_summary.csv
  Figure2_validation_summary.txt
"""

from __future__ import annotations

import argparse
import glob
import os
from pathlib import Path

REPO_ROOT = Path(__file__).resolve().parents[2]
from typing import Dict, Iterable, List, Optional, Tuple

import numpy as np
import pandas as pd
import matplotlib.pyplot as plt
from matplotlib.lines import Line2D
from matplotlib.patches import Patch
from matplotlib.ticker import FuncFormatter


AGE_ORDER = [
    "40-44 years", "45-49 years", "50-54 years", "55-59 years",
    "60-64 years", "65-69 years", "70-74 years", "75-79 years",
    "80-84 years", "85-89 years", "90-94 years", "95+ years"
]

CAUSE_ORDER = [
    "Chronic kidney disease",
    "Alzheimer's disease and other dementias",
]

CAUSE_LABEL = {
    "Chronic kidney disease": "Chronic kidney disease",
    "Alzheimer's disease and other dementias": "Alzheimer's disease and other dementias",
}

PANELS = [
    ("A", "Chronic kidney disease", 1990),
    ("B", "Chronic kidney disease", 2021),
    ("C", "Alzheimer's disease and other dementias", 1990),
    ("D", "Alzheimer's disease and other dementias", 2021),
]

SEX_ORDER = ["Female", "Male"]
SEX_COLORS = {
    "Female": "#E64B35",  # close to the original red/orange
    "Male": "#4DBBD5",    # close to the original blue
}

# =============================================================================
# CLICK-RUN SETTINGS FOR PYCHARM
# =============================================================================
# Public repository note: original local working comment translated or removed.
# Public repository note: original local working comment translated or removed.
# Public repository note: original local working comment translated or removed.
# Public repository note: original local working comment translated or removed.
INPUT_PATH = str(REPO_ROOT / "data" / "raw_public" / "gbd" / "gbd_figure2_daly_number_rate_global_age_sex.csv")
OUTPUT_DIR = str(REPO_ROOT / "reproduced_outputs" / "figure2")
NUMBER_SCALE = "millions"   # Options: "raw" or "millions"
DPI = 600


def normalize_text(x: object) -> str:
    """Normalize strings enough to handle curly apostrophes and excess spaces."""
    if pd.isna(x):
        return ""
    return str(x).replace("'", "'").replace("`", "'").strip()


def read_gbd_csvs(input_path: str) -> pd.DataFrame:
    """Read one CSV file or all CSV files in a folder and concatenate them."""
    p = Path(input_path)
    if p.is_file():
        files = [str(p)]
    elif p.is_dir():
        files = sorted(glob.glob(str(p / "*.csv")))
    else:
        raise FileNotFoundError(f"Input path not found: {input_path}")

    if not files:
        raise FileNotFoundError(f"No CSV files found in: {input_path}")

    frames = []
    for f in files:
        print(f"Reading: {f}")
        frames.append(pd.read_csv(f))
    df = pd.concat(frames, ignore_index=True)

    required_cols = {
        "measure_name", "location_name", "sex_name", "age_name",
        "cause_name", "metric_name", "year", "val"
    }
    missing = required_cols - set(df.columns)
    if missing:
        raise ValueError(
            "The GBD CSV is missing required columns: " + ", ".join(sorted(missing))
        )

    for col in ["measure_name", "location_name", "sex_name", "age_name", "cause_name", "metric_name"]:
        df[col] = df[col].map(normalize_text)
    df["year"] = pd.to_numeric(df["year"], errors="coerce").astype("Int64")
    df["val"] = pd.to_numeric(df["val"], errors="coerce")
    for col in ["lower", "upper"]:
        if col in df.columns:
            df[col] = pd.to_numeric(df[col], errors="coerce")
        else:
            df[col] = np.nan

    # Normalize ADOD cause spelling if curly apostrophe was present.
    df["cause_name"] = df["cause_name"].replace({
        "Alzheimer's disease and other dementias": "Alzheimer's disease and other dementias"
    })
    return df


def filter_figure2_data(df: pd.DataFrame) -> pd.DataFrame:
    """Filter to the exact Figure 2 analysis definition."""
    d = df[
        df["measure_name"].str.contains("DALY", case=False, na=False)
        & (df["location_name"] == "Global")
        & df["cause_name"].isin(CAUSE_ORDER)
        & df["metric_name"].isin(["Number", "Rate"])
        & df["sex_name"].isin(["Female", "Male", "Both"])
        & df["age_name"].isin(AGE_ORDER)
        & df["year"].isin([1990, 2021])
    ].copy()

    if d.empty:
        unique_summary = {
            "locations": sorted(df["location_name"].dropna().unique().tolist())[:20],
            "causes": sorted(df["cause_name"].dropna().unique().tolist())[:20],
            "metrics": sorted(df["metric_name"].dropna().unique().tolist()),
            "sexes": sorted(df["sex_name"].dropna().unique().tolist()),
            "ages": sorted(df["age_name"].dropna().unique().tolist())[:20],
            "years": sorted(df["year"].dropna().astype(int).unique().tolist())[:20],
        }
        raise ValueError(
            "No rows matched the Figure 2 filters. Check the GBD download selections.\n"
            f"Detected values include: {unique_summary}"
        )

    return d


def validate_data(d: pd.DataFrame, outdir: Path) -> None:
    """Write validation report and print missing combinations."""
    report_lines: List[str] = []
    report_lines.append("Figure 2 data validation\n")
    report_lines.append("Required plotting data: 2 causes x 2 years x 2 metrics x 2 sexes x 12 ages = 192 rows.\n")

    # Plotting rows exclude Both.
    plot_rows = d[d["sex_name"].isin(SEX_ORDER)]
    report_lines.append(f"Rows available for plotting, excluding Both: {len(plot_rows)}\n")

    expected = pd.MultiIndex.from_product(
        [CAUSE_ORDER, [1990, 2021], ["Number", "Rate"], SEX_ORDER, AGE_ORDER],
        names=["cause_name", "year", "metric_name", "sex_name", "age_name"]
    ).to_frame(index=False)

    observed = plot_rows[["cause_name", "year", "metric_name", "sex_name", "age_name"]].drop_duplicates()
    merged = expected.merge(observed, on=["cause_name", "year", "metric_name", "sex_name", "age_name"], how="left", indicator=True)
    missing = merged[merged["_merge"] == "left_only"].drop(columns="_merge")

    if not missing.empty:
        report_lines.append("\nMISSING REQUIRED COMBINATIONS:\n")
        report_lines.append(missing.to_string(index=False))
        print("WARNING: Missing required combinations. See Figure2_validation_summary.txt")
    else:
        report_lines.append("\nAll required plotting combinations are present.\n")
        print("All required plotting combinations are present.")

    # If Both rows are available, compare Both vs Female+Male for Number.
    number_rows = d[d["metric_name"] == "Number"].copy()
    if "Both" in number_rows["sex_name"].unique():
        both = number_rows[number_rows["sex_name"] == "Both"][["cause_name", "year", "age_name", "val"]].rename(columns={"val": "both_val"})
        sexsum = (
            number_rows[number_rows["sex_name"].isin(SEX_ORDER)]
            .groupby(["cause_name", "year", "age_name"], as_index=False)["val"].sum()
            .rename(columns={"val": "female_plus_male"})
        )
        comp = both.merge(sexsum, on=["cause_name", "year", "age_name"], how="inner")
        comp["abs_diff"] = comp["female_plus_male"] - comp["both_val"]
        comp["rel_diff_pct"] = np.where(comp["both_val"] != 0, comp["abs_diff"] / comp["both_val"] * 100, np.nan)
        comp.to_csv(outdir / "Figure2_Both_vs_sexsum_check.csv", index=False)
        report_lines.append("\nBoth-sex rows were found. Wrote Figure2_Both_vs_sexsum_check.csv.\n")
        report_lines.append(
            f"Maximum absolute relative difference between Both and Female+Male: "
            f"{np.nanmax(np.abs(comp['rel_diff_pct'])):.6f}%\n"
        )
    else:
        report_lines.append("\nBoth-sex rows were not found. This is OK for plotting; Female and Male are sufficient.\n")

    # Total DALYs by cause/year from sex-summed Number rows.
    totals = (
        number_rows[number_rows["sex_name"].isin(SEX_ORDER)]
        .groupby(["cause_name", "year"], as_index=False)["val"].sum()
        .rename(columns={"val": "total_DALYs_age40plus_female_plus_male"})
    )
    totals.to_csv(outdir / "Figure2_total_DALYs_40plus_by_cause_year.csv", index=False)
    report_lines.append("\nSex-summed total DALYs among ages 40+ by cause/year:\n")
    report_lines.append(totals.to_string(index=False))

    with open(outdir / "Figure2_validation_summary.txt", "w", encoding="utf-8") as f:
        f.write("\n".join(report_lines))


def make_peak_summary(d: pd.DataFrame, outdir: Path) -> pd.DataFrame:
    """Create age peak summaries for number and rate."""
    rows = []

    # Sex-specific peaks.
    for (cause, year, metric, sex), g in d[d["sex_name"].isin(SEX_ORDER)].groupby(["cause_name", "year", "metric_name", "sex_name"]):
        g = g.set_index("age_name").reindex(AGE_ORDER).reset_index()
        idx = g["val"].idxmax()
        rows.append({
            "summary_type": "sex_specific",
            "cause_name": cause,
            "year": int(year),
            "metric_name": metric,
            "sex_name": sex,
            "peak_age": g.loc[idx, "age_name"],
            "peak_value": g.loc[idx, "val"],
        })

    # Sex-summed absolute DALY number peaks.
    num = d[(d["metric_name"] == "Number") & d["sex_name"].isin(SEX_ORDER)]
    sexsum = num.groupby(["cause_name", "year", "age_name"], as_index=False)["val"].sum()
    for (cause, year), g in sexsum.groupby(["cause_name", "year"]):
        g = g.set_index("age_name").reindex(AGE_ORDER).reset_index()
        idx = g["val"].idxmax()
        rows.append({
            "summary_type": "female_plus_male_number",
            "cause_name": cause,
            "year": int(year),
            "metric_name": "Number",
            "sex_name": "Female+Male",
            "peak_age": g.loc[idx, "age_name"],
            "peak_value": g.loc[idx, "val"],
        })

    peak_df = pd.DataFrame(rows)
    peak_df.to_csv(outdir / "Figure2_peak_summary.csv", index=False)
    return peak_df


def format_raw_number(x: float, pos: int) -> str:
    return f"{x:,.0f}".replace(",", " ")


def format_million(x: float, pos: int) -> str:
    return f"{x:.1f}"


def plot_panel(ax: plt.Axes, d: pd.DataFrame, panel_label: str, cause: str, year: int,
               number_scale: str = "raw", show_panel_legend: bool = False) -> None:
    panel = d[(d["cause_name"] == cause) & (d["year"] == year) & d["sex_name"].isin(SEX_ORDER)].copy()
    if panel.empty:
        raise ValueError(f"No data for panel {panel_label}: {cause}, {year}")

    scale_factor = 1_000_000.0 if number_scale == "millions" else 1.0
    ylabel_left = "Number of DALYs (millions)" if number_scale == "millions" else "Number of DALYs"

    x = np.arange(len(AGE_ORDER))
    bar_width = 0.38
    offsets = {"Female": -bar_width / 2, "Male": bar_width / 2}

    ax_rate = ax.twinx()

    for sex in SEX_ORDER:
        num = (
            panel[(panel["metric_name"] == "Number") & (panel["sex_name"] == sex)]
            .set_index("age_name").reindex(AGE_ORDER).reset_index()
        )
        rate = (
            panel[(panel["metric_name"] == "Rate") & (panel["sex_name"] == sex)]
            .set_index("age_name").reindex(AGE_ORDER).reset_index()
        )

        if num["val"].isna().any() or rate["val"].isna().any():
            raise ValueError(f"Panel {panel_label} has missing ages for {sex}.")

        # Bar error bars for DALY numbers.
        y_num = num["val"].to_numpy(dtype=float) / scale_factor
        yerr = None
        if {"lower", "upper"}.issubset(num.columns) and num["lower"].notna().any() and num["upper"].notna().any():
            lower_err = np.maximum(num["val"].to_numpy(dtype=float) - num["lower"].to_numpy(dtype=float), 0) / scale_factor
            upper_err = np.maximum(num["upper"].to_numpy(dtype=float) - num["val"].to_numpy(dtype=float), 0) / scale_factor
            yerr = np.vstack([lower_err, upper_err])

        ax.bar(
            x + offsets[sex], y_num, width=bar_width,
            color=SEX_COLORS[sex], edgecolor="black", linewidth=0.4,
            yerr=yerr, error_kw={"elinewidth": 0.7, "capsize": 2, "capthick": 0.7, "ecolor": "#444444"},
            label=f"{sex} DALYs"
        )

        # Age-specific rate line and uncertainty band.
        y_rate = rate["val"].to_numpy(dtype=float)
        ax_rate.plot(x, y_rate, color=SEX_COLORS[sex], linewidth=1.6, label=f"{sex} rate")
        if {"lower", "upper"}.issubset(rate.columns) and rate["lower"].notna().any() and rate["upper"].notna().any():
            ax_rate.fill_between(
                x,
                rate["lower"].to_numpy(dtype=float),
                rate["upper"].to_numpy(dtype=float),
                color=SEX_COLORS[sex], alpha=0.22, linewidth=0
            )

    ax.set_xticks(x)
    ax.set_xticklabels(AGE_ORDER, rotation=60, ha="right", fontsize=8)
    ax.set_xlabel("Age group", fontsize=10, fontweight="bold")
    ax.set_ylabel(ylabel_left, fontsize=10, fontweight="bold")
    ax_rate.set_ylabel("Rate per 100,000 population", fontsize=10, fontweight="bold", rotation=270, labelpad=16)

    if number_scale == "millions":
        ax.yaxis.set_major_formatter(FuncFormatter(format_million))
    else:
        ax.yaxis.set_major_formatter(FuncFormatter(format_raw_number))
    ax_rate.yaxis.set_major_formatter(FuncFormatter(format_raw_number))

    title = f"{CAUSE_LABEL[cause]} - DALYs (Disability-Adjusted Life Years)\nLocation: Global | Year: {year}"
    ax.set_title(title, loc="left", fontsize=10, fontweight="bold", pad=4)

    # Panel letter.
    ax.text(-0.10, 1.08, panel_label, transform=ax.transAxes, fontsize=22, fontweight="bold", va="top", ha="left")

    ax.spines["top"].set_visible(False)
    ax_rate.spines["top"].set_visible(False)
    ax.grid(axis="y", linestyle="--", linewidth=0.4, alpha=0.35)

    if show_panel_legend:
        bar_handles = [Patch(facecolor=SEX_COLORS[s], edgecolor="black", label=s) for s in SEX_ORDER]
        line_handles = [Line2D([0], [0], color=SEX_COLORS[s], linewidth=1.8, label=s) for s in SEX_ORDER]
        leg1 = ax.legend(handles=bar_handles, title="Sex", loc="upper left", bbox_to_anchor=(1.16, 0.66), frameon=False, fontsize=8, title_fontsize=8)
        ax.add_artist(leg1)
        ax_rate.legend(handles=line_handles, loc="upper left", bbox_to_anchor=(1.16, 0.39), frameon=False, fontsize=8, title="", title_fontsize=8)


def draw_figure2(d: pd.DataFrame, outdir: Path, number_scale: str = "raw", dpi: int = 600) -> None:
    plt.rcParams.update({
        "font.family": "sans-serif",
        "font.sans-serif": ["Arial", "DejaVu Sans", "Liberation Sans"],
        "axes.linewidth": 0.8,
        "pdf.fonttype": 42,
        "ps.fonttype": 42,
    })

    fig, axes = plt.subplots(2, 2, figsize=(14, 10), constrained_layout=False)
    axes_flat = axes.flatten()

    for i, (letter, cause, year) in enumerate(PANELS):
        show_legend = i in [1, 3]  # place legends on right-side panels only, like the original style
        plot_panel(axes_flat[i], d, letter, cause, year, number_scale=number_scale, show_panel_legend=show_legend)

    plt.subplots_adjust(left=0.07, right=0.88, top=0.95, bottom=0.10, wspace=0.48, hspace=0.44)

    for ext in ["png", "pdf", "tif"]:
        out = outdir / f"Figure2_redrawn.{ext}"
        fig.savefig(out, dpi=dpi, bbox_inches="tight")
        print(f"Saved: {out}")
    plt.close(fig)


def resolve_input_path(input_arg: Optional[str]) -> str:
    """Resolve an input path for both command-line use and PyCharm click-run use."""
    script_dir = Path(__file__).resolve().parent

    candidates = []
    if input_arg:
        candidates.append(Path(input_arg))
    if INPUT_PATH:
        candidates.append(Path(INPUT_PATH))
        if not Path(INPUT_PATH).is_absolute():
            candidates.append(script_dir / INPUT_PATH)
    candidates.append(script_dir / "raw")

    for p in candidates:
        if p.exists():
            return str(p)

    # Last fallback: look for likely Figure 2 GBD CSVs in the script directory.
    likely_csvs = []
    for pat in ["*figure2*.csv", "*Figure2*.csv", "*gbd*.csv", "*GBD*.csv"]:
        likely_csvs.extend(script_dir.glob(pat))
    likely_csvs = sorted(set(likely_csvs))
    if likely_csvs:
        print("No input folder was found, but likely GBD CSV files were detected in the script directory:")
        for f in likely_csvs:
            print(f"  - {f.name}")
        return str(script_dir)

    raise FileNotFoundError(
        "No input CSV/folder was found.\n"
        "Please either:\n"
        "  1) use the repository-relative GBD CSV path set in INPUT_PATH; or\n"
        "  2) edit INPUT_PATH at the top of this script; or\n"
        "  3) run with --input \"path_to_csv_or_folder\"."
    )


def main() -> None:
    parser = argparse.ArgumentParser(description="Redraw Figure 2 from downloaded GBD data.")
    parser.add_argument("--input", required=False, default=None, help="Path to one GBD CSV file or a folder containing GBD CSV files.")
    parser.add_argument("--outdir", default=OUTPUT_DIR, help="Output folder.")
    parser.add_argument("--number-scale", choices=["raw", "millions"], default=NUMBER_SCALE, help="Left y-axis scale for DALY numbers.")
    parser.add_argument("--dpi", type=int, default=DPI, help="Output resolution for png/tif.")
    args = parser.parse_args()

    input_path = resolve_input_path(args.input)
    print(f"Using input: {input_path}")

    outdir = Path(args.outdir)
    if not outdir.is_absolute():
        outdir = Path(__file__).resolve().parent / outdir
    outdir.mkdir(parents=True, exist_ok=True)
    print(f"Output folder: {outdir}")

    raw = read_gbd_csvs(input_path)
    d = filter_figure2_data(raw)
    d.to_csv(outdir / "Figure2_clean_plot_data.csv", index=False)

    validate_data(d, outdir)
    peak_df = make_peak_summary(d, outdir)
    draw_figure2(d, outdir, number_scale=args.number_scale, dpi=args.dpi)

    print("\nPeak summary:")
    print(peak_df.to_string(index=False))
    print(f"\nDone. Check outputs in: {outdir}")


if __name__ == "__main__":
    main()
