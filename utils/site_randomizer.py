#!/usr/bin/env python3
"""Site randomizer with optional stratification.

Use-case:
  - Randomly assign sampling sites into N groups
  - Optionally balance assignments across a stratification column (e.g., region/season/source)

This script is intentionally generic and portfolio-safe:
  - No hard-coded file paths or project identifiers
  - Works with any CSV/TSV that has a site/name column
"""

from __future__ import annotations

import argparse
import random
from typing import Dict, List, Optional

import pandas as pd


def parse_exclusions(exclusions_csv: Optional[str]) -> List[str]:
    if not exclusions_csv:
        return []
    # allow comma-separated values, trimming whitespace
    return [x.strip() for x in exclusions_csv.split(",") if x.strip()]


def balanced_assignments(
    df: pd.DataFrame,
    num_groups: int,
    stratify_by: Optional[str],
    seed: Optional[int],
) -> pd.DataFrame:
    if num_groups < 1:
        raise ValueError("num_groups must be >= 1")

    rng = random.Random(seed)
    out = df.copy()

    group_labels = list(range(1, num_groups + 1))

    if stratify_by and stratify_by in out.columns:
        # Distribute each stratum across groups in a round-robin manner.
        assigned_groups: List[int] = []
        for _, sub in out.groupby(stratify_by, sort=True):
            idx = list(sub.index)
            rng.shuffle(idx)
            for j, row_idx in enumerate(idx):
                assigned_groups.append((row_idx, group_labels[j % num_groups]))
        # Write assignments in original row order
        group_map = {row_idx: grp for row_idx, grp in assigned_groups}
        out["group"] = [group_map[i] for i in out.index]
    else:
        # Fully random assignment
        idx = list(out.index)
        rng.shuffle(idx)
        group_map = {}
        for j, row_idx in enumerate(idx):
            group_map[row_idx] = group_labels[j % num_groups]
        out["group"] = [group_map[i] for i in out.index]

    return out


def main() -> None:
    ap = argparse.ArgumentParser(description="Randomly assign sites into groups with optional stratification.")
    ap.add_argument("--input", required=True, help="Input CSV/TSV file")
    ap.add_argument("--output", required=True, help="Output CSV path")
    ap.add_argument("--sep", default=",", help="Input separator: ',' for CSV, '\t' for TSV (default: ',')")
    ap.add_argument("--site-col", default="Name", help="Column containing site names (default: Name)")
    ap.add_argument("--exclude", default="", help="Comma-separated site names to exclude")
    ap.add_argument("--stratify-by", default="", help="Column to balance assignments by")
    ap.add_argument("--num-groups", type=int, default=2, help="Number of groups (default: 2)")
    ap.add_argument("--seed", type=int, default=None, help="Random seed (default: none)")
    args = ap.parse_args()

    df = pd.read_csv(args.input, sep=args.sep)
    if args.site_col not in df.columns:
        raise ValueError(f"--site-col '{args.site_col}' not found in input columns: {list(df.columns)}")

    exclusions = set(parse_exclusions(args.exclude))
    if exclusions:
        df = df[~df[args.site_col].astype(str).isin(exclusions)].copy()

    strat = args.stratify_by.strip() or None
    df_out = balanced_assignments(df, args.num_groups, strat, args.seed)

    df_out.to_csv(args.output, index=False)
    print(f"Wrote: {args.output} (n={len(df_out)})")


if __name__ == "__main__":
    main()
