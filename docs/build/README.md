# How the website data are built

The website (everything in `docs/`) is kept separate from the replication code in `R/`.
These two scripts create the two data files the website reads; they do not change anything in `R/` or `output/`.

| Script | Creates | Run from the repository root |
|---|---|---|
| `website_data.R` | `docs/data.js` (all numbers on the website) and `munic_to_microreg.csv` | `source("docs/build/website_data.R")` in R, after `R/00_master.R` has run once |

If R stops at the accented column names of the IBGE file, run it in a UTF-8 locale, e.g. `LC_ALL=C.UTF-8 Rscript -e 'source("docs/build/website_data.R", encoding = "UTF-8")'`.
| `build_map_shapes.py` | `docs/map-shapes.js` (outlines of the 558 microregions) | `python docs/build/build_map_shapes.py` (needs `pip install shapely`) |

`website_data.R` re-uses the replication's functions (`R/functions.R`) and soybean extension (`R/14_extension.R`) and checks that its results equal the paper's Table 1.
`build_map_shapes.py` downloads public IBGE-based boundaries from GitHub (fititnt/gis-dataset-brasil for 554 microregions; the 4 missing ones are merged from municipal boundaries in tbrugz/geodata-br).

Both output files are already included, so the website works without running anything: open `docs/index.html`, or publish `docs/` with GitHub Pages (Settings → Pages → branch `main`, folder `/docs`).
