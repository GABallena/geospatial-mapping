#!/usr/bin/env python3
"""
prep_addresses.py
Builds clean, geocoder-friendly address strings from the healthcare facility CSVs.

Usage:
  python3 prep_addresses.py \
    --gov healthcare_government.csv \
    --priv healthcare_private.csv \
    --out healthcare_facilities_prepped.csv

Options:
  --gov, --priv : Paths to the government and private CSVs (either or both).
  --out         : Output CSV path for the combined, prepped file.
  --split-out   : (optional) Directory to also write separate *_prepped.csv files.
"""
import argparse
import pandas as pd

# Default country suffix for addresses. Override via --country.
COUNTRY_DEFAULT = "Country"
import numpy as np
from pathlib import Path

REQUIRED_COLS = [
    "NAME OF FACILITY",
    "ADDRESS",
    "CITY/MUNICIPALITY",
    "PROVINCE",
]

def _clean_str(x):
    if pd.isna(x):
        return ""
    s = str(x).strip()
    # Collapse internal whitespace
    s = " ".join(s.split())
    # Remove lingering commas at ends
    s = s.strip(",;")
    return s

def build_full_address(row, country):
    name = _clean_str(row.get("NAME OF FACILITY", ""))
    addr = _clean_str(row.get("ADDRESS", ""))
    city = _clean_str(row.get("CITY/MUNICIPALITY", ""))
    prov = _clean_str(row.get("PROVINCE", ""))

    parts = [name, addr, city, prov, country]
    parts = [p for p in parts if p]
    return ", ".join(parts)

def build_alt1(row, country):
    # Less specific: omit street address
    name = _clean_str(row.get("NAME OF FACILITY", ""))
    city = _clean_str(row.get("CITY/MUNICIPALITY", ""))
    prov = _clean_str(row.get("PROVINCE", ""))
    parts = [name, city, prov, country]
    parts = [p for p in parts if p]
    return ", ".join(parts)

def build_alt2(row, country):
    # City + Province only
    city = _clean_str(row.get("CITY/MUNICIPALITY", ""))
    prov = _clean_str(row.get("PROVINCE", ""))
    parts = [city, prov, country]
    parts = [p for p in parts if p]
    return ", ".join(parts)

def prep_df(df, source_label, country):
    # Ensure required columns exist
    missing = [c for c in REQUIRED_COLS if c not in df.columns]
    if missing:
        raise ValueError(f"Missing columns in input: {missing}")
    # Keep a smaller set plus useful IDs if present
    keep_cols = [c for c in [
        "NHFR CODE","NAME OF FACILITY","ADDRESS","CITY/MUNICIPALITY","PROVINCE",
        "REGION","OWNERSHIP","CLASSIFICATION BY FUNCTION","INSTITUTIONAL CHARACTER",
        "LICENSE NO.","VALIDITY FROM","VALIDITY UNTIL","APPLICATION STATUS"
    ] if c in df.columns]
    df = df[keep_cols].copy()

    # Clean strings
    for col in ["NAME OF FACILITY","ADDRESS","CITY/MUNICIPALITY","PROVINCE"]:
        if col in df.columns:
            df[col] = df[col].map(_clean_str)

    df["FULL_ADDRESS"] = df.apply(build_full_address, axis=1)
    df["ALT_ADDRESS_1"] = df.apply(build_alt1, axis=1)
    df["ALT_ADDRESS_2"] = df.apply(build_alt2, axis=1)
    df["SOURCE"] = source_label
    return df

def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--gov", type=str, default=None, help="Path to government CSV")
    ap.add_argument("--priv", type=str, default=None, help="Path to private CSV")
    ap.add_argument("--out", type=str, default="healthcare_facilities_prepped.csv")
    ap.add_argument("--split-out", type=str, default=None, help="Optional directory to also write separate gov/private prepped CSVs")
    args = ap.parse_args()

    frames = []
    if args.gov:
        gov = pd.read_csv(args.gov)
        gov_p = prep_df(gov, "Government")
        frames.append(gov_p)
        if args.split_out:
            Path(args.split_out).mkdir(parents=True, exist_ok=True)
            gov_p.to_csv(str(Path(args.split_out) / "healthcare_government_prepped.csv"), index=False)

    if args.priv:
        priv = pd.read_csv(args.priv)
        priv_p = prep_df(priv, "Private")
        frames.append(priv_p)
        if args.split_out:
            Path(args.split_out).mkdir(parents=True, exist_ok=True)
            priv_p.to_csv(str(Path(args.split_out) / "healthcare_private_prepped.csv"), index=False)

    if not frames:
        raise SystemExit("No inputs provided. Use --gov and/or --priv")

    combined = pd.concat(frames, ignore_index=True)

    # Deduplicate by FULL_ADDRESS + NAME, keep first
    dedup_keys = ["NAME OF FACILITY", "FULL_ADDRESS"]
    have_keys = [k for k in dedup_keys if k in combined.columns]
    combined = combined.drop_duplicates(subset=have_keys, keep="first")

    combined.to_csv(args.out, index=False)
    print(f"Wrote {len(combined):,} rows to {args.out}")
    if args.split_out:
        print(f"Also wrote per-source files in {args.split_out}")

if __name__ == "__main__":
    main()
