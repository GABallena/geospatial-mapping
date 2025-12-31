# geospatial-mapping

Geospatial analysis and mapping templates for environmental / surveillance-style datasets.

This repo focuses on reproducible:
- coordinate cleaning and validation
- joins between sampling metadata and spatial layers
- choropleths / point maps / time faceting
- export of publication-ready figures

## Typical contents
- `scripts/` — data cleaning, spatial joins, plotting
- `shapes/` — **optional** local-only shapefiles (do not commit restricted layers)
- `outputs/` — rendered maps (ignored)

## Quick start
1. Put your local data into `data/` (ignored).
2. Run scripts from repo root.

Example:
```bash
Rscript scripts/01_clean_coordinates.R
Rscript scripts/02_make_maps.R
```

## License
MIT — see `LICENSE`.
