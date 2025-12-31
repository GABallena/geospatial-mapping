#!/usr/bin/env python3
"""
geocode_osm.py
Geocode a CSV of facilities using OpenStreetMap Nominatim via geopy.

Usage:
  python3 geocode_osm.py \
    --input healthcare_facilities_prepped.csv \
    --out healthcare_facilities_geocoded.csv \
    --address-col FULL_ADDRESS \
    --user-agent "Portfolio-Geocoder (your_email@example.com)"

Tips:
- Include a contact email/URL in user agent per Nominatim policy.
- Script is resumable: if output exists, it will skip rows with existing lat/lon.
- Rate-limited at ~1 req/sec by default.

Env vars (optional):
  NOMINATIM_EMAIL : Appended to user-agent if provided.
  NOMINATIM_URL   : Alternate Nominatim endpoint domain (default: 'nominatim.openstreetmap.org')
"""
import argparse
import os
import sys
import time
import pandas as pd
from geopy.geocoders import Nominatim
from geopy.extra.rate_limiter import RateLimiter

def _mk_user_agent(cli_user_agent: str):
    ua = cli_user_agent or "Portfolio-Geocoder"
    email = os.environ.get("NOMINATIM_EMAIL")
    if email and email not in ua:
        ua = f"{ua} ({email})"
    return ua

def _mk_geolocator(user_agent: str, timeout: int = 10):
    domain = os.environ.get("NOMINATIM_URL", "nominatim.openstreetmap.org")
    return Nominatim(user_agent=user_agent, timeout=timeout, domain=domain, scheme="https")

def _geocode_with_fallbacks(geocode, row, cols):
    # Try FULL_ADDRESS then ALT1 then ALT2
    q_primary = row.get(cols["primary"], "")
    if q_primary:
        loc = geocode(q_primary)
        if loc:
            return loc, "primary"
    q_alt1 = row.get(cols["alt1"], "")
    if q_alt1:
        loc = geocode(q_alt1)
        if loc:
            return loc, "alt1"
    q_alt2 = row.get(cols["alt2"], "")
    if q_alt2:
        loc = geocode(q_alt2)
        if loc:
            return loc, "alt2"
    return None, None

def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--input", required=True, help="Input CSV (prepped)")
    ap.add_argument("--out", default=None, help="Output CSV (default: <input_basename>_geocoded.csv)")
    ap.add_argument("--address-col", default="FULL_ADDRESS", help="Primary address column to use first")
    ap.add_argument("--user-agent", default=None, help="Nominatim user agent (include contact email/URL)")
    ap.add_argument("--min-delay", type=float, default=1.05, help="Min delay between requests (sec)")
    ap.add_argument("--save-every", type=int, default=25, help="Save progress every N rows")
    ap.add_argument("--timeout", type=int, default=15, help="Geocoder timeout (sec)")
    args = ap.parse_args()

    out_path = args.out or (os.path.splitext(args.input)[0] + "_geocoded.csv")
    user_agent = _mk_user_agent(args.user_agent)
    geolocator = _mk_geolocator(user_agent, timeout=args.timeout)

    geocode = RateLimiter(
        geolocator.geocode,
        min_delay_seconds=args.min_delay,
        swallow_exceptions=True,
        max_retries=2,
        error_wait_seconds=2.0
    )

    # Load input
    df = pd.read_csv(args.input)
    # Prepare output / resume
    out_df = None
    if os.path.exists(out_path):
        out_df = pd.read_csv(out_path)
        # Merge existing results so we can resume
        cols_to_keep = [c for c in ["Latitude","Longitude","Geo_display_name","Geo_type","Geo_class","Geo_importance","Geo_bbox","Geo_source"] if c in out_df.columns]
        merge_cols = [c for c in ["NAME OF FACILITY","FULL_ADDRESS","ALT_ADDRESS_1","ALT_ADDRESS_2"] if c in df.columns and c in out_df.columns]
        if cols_to_keep and merge_cols:
            df = df.merge(out_df[merge_cols + cols_to_keep], on=merge_cols, how="left")
        print(f"Resuming from existing file with {len(out_df)} rows: {out_path}")

    # Ensure result columns exist
    for c in ["Latitude","Longitude","Geo_display_name","Geo_type","Geo_class","Geo_importance","Geo_bbox","Geo_source"]:
        if c not in df.columns:
            df[c] = None

    cols = {"primary": args.address_col, "alt1": "ALT_ADDRESS_1", "alt2": "ALT_ADDRESS_2"}

    processed = 0
    total = len(df)
    for idx, row in df.iterrows():
        if pd.notna(row["Latitude"]) and pd.notna(row["Longitude"]):
            continue  # already done
        loc, which = _geocode_with_fallbacks(geocode, row, cols)
        if loc:
            df.at[idx, "Latitude"] = loc.latitude
            df.at[idx, "Longitude"] = loc.longitude
            df.at[idx, "Geo_display_name"] = getattr(loc, "address", None)
            df.at[idx, "Geo_type"] = getattr(loc, "raw", {}).get("type")
            df.at[idx, "Geo_class"] = getattr(loc, "raw", {}).get("class")
            df.at[idx, "Geo_importance"] = getattr(loc, "raw", {}).get("importance")
            df.at[idx, "Geo_bbox"] = str(getattr(loc, "raw", {}).get("boundingbox"))
            df.at[idx, "Geo_source"] = f"nominatim:{which}"
        processed += 1
        if processed % args.save_every == 0:
            df.to_csv(out_path, index=False)
            print(f"[{processed}/{total}] progress saved -> {out_path}")
    # Final save
    df.to_csv(out_path, index=False)
    print(f"Done. Wrote {len(df):,} rows to {out_path}")

if __name__ == "__main__":
    try:
        main()
    except KeyboardInterrupt:
        print("Interrupted, saving partial results if any...")
