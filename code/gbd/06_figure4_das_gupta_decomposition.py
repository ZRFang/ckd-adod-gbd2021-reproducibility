#!/usr/bin/env python3
# -*- coding: utf-8 -*-
"""
Figure 4 decomposition plot for DALY changes, 1990-2021.

Key corrections compared with the original script:
1) Validates that DALY and population inputs are 40+ age-specific absolute numbers.
2) Supports a true order-averaged Das Gupta / Shapley-style decomposition of total DALY change
   into population growth, population aging, and epidemiological change.
3) Plots positive and negative components around zero separately, so negative components are not
   hidden as positive-looking stacked segments.

Usage examples:
    python Figure4_decomposition_corrected_signed.py \
        --daly input_daly.csv --pop input_pop.csv --method das_gupta

    python Figure4_decomposition_corrected_signed.py \
        --daly input_daly.csv --pop input_pop.csv --method stepwise
"""

from __future__ import annotations

import argparse
import itertools
import re
from pathlib import Path

import numpy as np
import pandas as pd
import matplotlib.pyplot as plt

REPO_ROOT = Path(__file__).resolve().parents[2]
REPRODUCED_OUTPUTS = REPO_ROOT / "reproduced_outputs"
REPRODUCED_OUTPUTS.mkdir(exist_ok=True)

AGE_ORDER = [
    "40-44 years", "45-49 years", "50-54 years", "55-59 years",
    "60-64 years", "65-69 years", "70-74 years", "75-79 years",
    "80-84 years", "85-89 years", "90-94 years", "95+ years"
]

LOCATION_ORDER = ["Global", "High SDI", "High-middle SDI", "Middle SDI", "Low-middle SDI", "Low SDI"]

CAUSES = [
    "Chronic kidney disease",
    "Alzheimer's disease and other dementias",
]

CAUSE_LABELS = {
    "Chronic kidney disease": "Chronic kidney disease",
    "Alzheimer's disease and other dementias": "Alzheimer's disease and other dementias",
}

COMPONENTS = ["Population growth", "Population aging", "Epidemiological change"]

# Kept close to the original palette for continuity.
COLORS = {
    "Population growth": "#4575b4",
    "Population aging": "#fc8d59",
    "Epidemiological change": "#91bfdb",
}


def _clean_columns(df: pd.DataFrame) -> pd.DataFrame:
    df = df.copy()
    df.columns = [c.strip() for c in df.columns]
    return df


def _require_columns(df: pd.DataFrame, required: list[str], label: str) -> None:
    missing = [c for c in required if c not in df.columns]
    if missing:
        raise ValueError(f"{label} is missing required columns: {missing}")


def _validate_no_duplicates(df: pd.DataFrame, keys: list[str], label: str) -> None:
    dup = df[df.duplicated(keys, keep=False)]
    if not dup.empty:
        example = dup[keys].head(10).to_string(index=False)
        raise ValueError(f"{label} has duplicated key rows. First duplicated keys:\n{example}")


def load_and_merge(daly_path: str | Path, pop_path: str | Path) -> pd.DataFrame:
    daly = _clean_columns(pd.read_csv(daly_path))
    pop = _clean_columns(pd.read_csv(pop_path))

    _require_columns(
        daly,
        ["measure_name", "location_name", "sex_name", "age_name", "cause_name", "metric_name", "year", "val"],
        "DALY file",
    )
    _require_columns(
        pop,
        ["measure_name", "location_name", "sex_name", "age_name", "metric_name", "year", "val"],
        "Population file",
    )

    daly_f = daly[
        daly["measure_name"].astype(str).str.contains("DALY", case=False, na=False)
        & daly["cause_name"].isin(CAUSES)
        & daly["sex_name"].eq("Both")
        & daly["location_name"].isin(LOCATION_ORDER)
        & daly["age_name"].isin(AGE_ORDER)
        & daly["metric_name"].eq("Number")
        & daly["year"].isin([1990, 2021])
    ].copy()

    pop_f = pop[
        pop["measure_name"].astype(str).str.contains("Population", case=False, na=False)
        & pop["sex_name"].eq("Both")
        & pop["location_name"].isin(LOCATION_ORDER)
        & pop["age_name"].isin(AGE_ORDER)
        & pop["metric_name"].eq("Number")
        & pop["year"].isin([1990, 2021])
    ].copy()

    if daly_f.empty:
        raise ValueError("No DALY rows remain after filtering. Check cause names, metric_name, sex_name, age_name, and year.")
    if pop_f.empty:
        raise ValueError("No population rows remain after filtering. Check metric_name, sex_name, age_name, and year.")

    _validate_no_duplicates(daly_f, ["cause_name", "location_name", "year", "age_name"], "DALY file")
    _validate_no_duplicates(pop_f, ["location_name", "year", "age_name"], "Population file")

    expected_daly_rows = len(CAUSES) * len(LOCATION_ORDER) * 2 * len(AGE_ORDER)
    expected_pop_rows = len(LOCATION_ORDER) * 2 * len(AGE_ORDER)
    if len(daly_f) != expected_daly_rows:
        print(f"WARNING: expected {expected_daly_rows} DALY rows after filtering, got {len(daly_f)}.")
    if len(pop_f) != expected_pop_rows:
        print(f"WARNING: expected {expected_pop_rows} population rows after filtering, got {len(pop_f)}.")

    merged = pd.merge(
        daly_f,
        pop_f[["location_name", "year", "age_name", "val"]],
        on=["location_name", "year", "age_name"],
        how="inner",
        suffixes=("_daly", "_pop"),
    )

    if merged.empty:
        raise ValueError("Merged DALY-population data are empty. Check location, year, and age-group matching.")

    return merged


def burden(total_population: float, age_structure: np.ndarray, age_specific_rate: np.ndarray) -> float:
    """Total DALYs = total population * sum(age structure * age-specific DALY rate per person)."""
    return float(total_population * np.sum(age_structure * age_specific_rate))


def get_vectors(sub: pd.DataFrame) -> tuple[float, float, np.ndarray, np.ndarray, np.ndarray, np.ndarray, float, float]:
    # Align all arrays by a fixed age order.
    p0 = sub[sub["year"].eq(1990)].set_index("age_name").loc[AGE_ORDER, "val_pop"].to_numpy(float)
    p1 = sub[sub["year"].eq(2021)].set_index("age_name").loc[AGE_ORDER, "val_pop"].to_numpy(float)
    d0 = sub[sub["year"].eq(1990)].set_index("age_name").loc[AGE_ORDER, "val_daly"].to_numpy(float)
    d1 = sub[sub["year"].eq(2021)].set_index("age_name").loc[AGE_ORDER, "val_daly"].to_numpy(float)

    if np.any(p0 <= 0) or np.any(p1 <= 0):
        raise ValueError("Population contains zero or negative values; cannot compute age-specific rates.")

    n0, n1 = p0.sum(), p1.sum()
    s0, s1 = p0 / n0, p1 / n1
    r0, r1 = d0 / p0, d1 / p1
    b0, b1 = burden(n0, s0, r0), burden(n1, s1, r1)
    return n0, n1, s0, s1, r0, r1, b0, b1


def decompose_stepwise(n0: float, n1: float, s0: np.ndarray, s1: np.ndarray, r0: np.ndarray, r1: np.ndarray) -> dict[str, float]:
    """Reproduces the original one-path decomposition: population size -> age structure -> rates."""
    return {
        "Population growth": burden(n1, s0, r0) - burden(n0, s0, r0),
        "Population aging": burden(n1, s1, r0) - burden(n1, s0, r0),
        "Epidemiological change": burden(n1, s1, r1) - burden(n1, s1, r0),
    }


def decompose_das_gupta(n0: float, n1: float, s0: np.ndarray, s1: np.ndarray, r0: np.ndarray, r1: np.ndarray) -> dict[str, float]:
    """
    Order-averaged Das Gupta / Shapley-style decomposition.
    The contribution of each factor is averaged over all 3! possible update orders.
    """
    contrib = {component: 0.0 for component in COMPONENTS}
    variables = ["Population growth", "Population aging", "Epidemiological change"]

    for order in itertools.permutations(variables):
        state = {"N": n0, "S": s0, "R": r0}
        prev = burden(state["N"], state["S"], state["R"])

        for component in order:
            new_state = state.copy()
            if component == "Population growth":
                new_state["N"] = n1
            elif component == "Population aging":
                new_state["S"] = s1
            elif component == "Epidemiological change":
                new_state["R"] = r1
            else:
                raise AssertionError(component)

            curr = burden(new_state["N"], new_state["S"], new_state["R"])
            contrib[component] += curr - prev
            state = new_state
            prev = curr

    return {k: v / 6.0 for k, v in contrib.items()}


def calculate_results(merged: pd.DataFrame, method: str) -> pd.DataFrame:
    rows = []
    for cause in CAUSES:
        for location in LOCATION_ORDER:
            sub = merged[(merged["cause_name"].eq(cause)) & (merged["location_name"].eq(location))]
            expected = 2 * len(AGE_ORDER)
            if len(sub) != expected:
                raise ValueError(f"{cause}, {location}: expected {expected} merged rows, got {len(sub)}")

            n0, n1, s0, s1, r0, r1, b0, b1 = get_vectors(sub)
            if method == "stepwise":
                raw = decompose_stepwise(n0, n1, s0, s1, r0, r1)
            elif method == "das_gupta":
                raw = decompose_das_gupta(n0, n1, s0, s1, r0, r1)
            else:
                raise ValueError("method must be 'stepwise' or 'das_gupta'")

            net = b1 - b0
            baseline = b0
            row = {
                "cause_name": cause,
                "location_name": location,
                "DALYs_1990": b0,
                "DALYs_2021": b1,
                "Net change": net / baseline * 100.0,
            }
            for component in COMPONENTS:
                row[component] = raw[component] / baseline * 100.0
            row["Component sum"] = sum(row[c] for c in COMPONENTS)
            row["Check: component sum minus net"] = row["Component sum"] - row["Net change"]
            rows.append(row)

    return pd.DataFrame(rows)


def slugify(text: str) -> str:
    text = re.sub(r"[^A-Za-z0-9]+", "_", text).strip("_")
    return text or "figure"


def plot_signed(results: pd.DataFrame, method: str, output_prefix: str) -> None:
    fig, axes = plt.subplots(1, 2, figsize=(16, 5.2), sharey=False)

    for ax, panel, cause in zip(axes, ["A", "B"], CAUSES):
        df = results[results["cause_name"].eq(cause)].set_index("location_name").loc[LOCATION_ORDER].reset_index()
        x = np.arange(len(df))
        width = 0.62

        pos_bottom = np.zeros(len(df))
        neg_bottom = np.zeros(len(df))

        for component in COMPONENTS:
            vals = df[component].to_numpy(float)
            pos = np.where(vals > 0, vals, 0.0)
            neg = np.where(vals < 0, vals, 0.0)
            ax.bar(x, pos, width, bottom=pos_bottom, color=COLORS[component], alpha=0.9, label=component)
            ax.bar(x, neg, width, bottom=neg_bottom, color=COLORS[component], alpha=0.9)
            pos_bottom += pos
            neg_bottom += neg

        ax.scatter(x, df["Net change"], color="black", s=54, zorder=5, label="Net change")
        ax.axhline(0, color="black", linewidth=0.8)
        ax.grid(axis="y", linestyle="--", alpha=0.25)
        ax.set_xticks(x)
        ax.set_xticklabels(df["location_name"], rotation=25, ha="right")
        ax.set_title(f"{panel}. {CAUSE_LABELS[cause]}", loc="left", fontsize=12, fontweight="bold")
        ax.set_ylabel("Change in DALYs (%)")

        # Leave enough room for negative components and net dots.
        y_min = min(float(np.min(neg_bottom)), float(df["Net change"].min()), 0.0)
        y_max = max(float(np.max(pos_bottom)), float(df["Net change"].max()), 0.0)
        pad = 0.08 * (y_max - y_min if y_max > y_min else 1.0)
        ax.set_ylim(y_min - pad, y_max + pad)

        ax.spines["top"].set_visible(False)
        ax.spines["right"].set_visible(False)

    handles, labels = axes[0].get_legend_handles_labels()
    fig.legend(handles, labels, loc="upper center", ncol=4, frameon=False, bbox_to_anchor=(0.5, 1.03))
    fig.suptitle(f"Decomposition of changes in DALYs, 1990-2021 ({method.replace('_', ' ').title()})", y=1.08, fontsize=13, fontweight="bold")
    fig.tight_layout(rect=(0, 0, 1, 0.97))

    png = f"{output_prefix}_{method}_signed.png"
    pdf = f"{output_prefix}_{method}_signed.pdf"
    tif = f"{output_prefix}_{method}_signed.tif"
    fig.savefig(png, dpi=300, bbox_inches="tight")
    fig.savefig(pdf, dpi=300, bbox_inches="tight")
    fig.savefig(tif, dpi=300, bbox_inches="tight")
    plt.close(fig)
    print(f"Saved: {png}, {pdf}, {tif}")


def main() -> None:
    parser = argparse.ArgumentParser(description="Corrected Figure 4 decomposition with signed plotting.")
    parser.add_argument("--daly", default=str(REPO_ROOT / "data" / "raw_public" / "gbd" / "figure4_input_daly.csv"), help="Path to Figure 4 DALY input CSV")
    parser.add_argument("--pop", default=str(REPO_ROOT / "data" / "raw_public" / "gbd" / "figure4_input_population.csv"), help="Path to Figure 4 population input CSV")
    parser.add_argument("--method", choices=["das_gupta", "stepwise"], default="das_gupta", help="Decomposition method")
    parser.add_argument("--output-prefix", default=str(REPRODUCED_OUTPUTS / "Figure4_decomposition"), help="Output file prefix")
    args = parser.parse_args()

    merged = load_and_merge(args.daly, args.pop)
    results = calculate_results(merged, args.method)

    csv_path = f"{args.output_prefix}_{args.method}_results.csv"
    results.to_csv(csv_path, index=False)
    print(results[["cause_name", "location_name", *COMPONENTS, "Net change", "Check: component sum minus net"]].round(3).to_string(index=False))
    print(f"Saved: {csv_path}")

    # Warn if the additive check is not approximately zero.
    max_abs_error = results["Check: component sum minus net"].abs().max()
    if max_abs_error > 1e-6:
        print(f"WARNING: component sum minus net has max absolute error {max_abs_error:.6g}")

    plot_signed(results, args.method, args.output_prefix)


if __name__ == "__main__":
    main()
