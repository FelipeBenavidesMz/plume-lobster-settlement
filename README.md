# plume-lobster-settlement

[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.24661710.svg)](https://doi.org/10.5281/zenodo.24661710)

Shiny application (**LobsterFreq**) to explore the relationship between **river
plume area** in the Gulf of Maine and **American lobster settlement**, by
basin-to-sea zone and year, 2002–2023.

**Live app:** https://ifbenavidesm.shinyapps.io/lobster-freq/

Companion application: **GoM River Plumes Viewer**, the daily plume viewer this
analysis is built on.

---

## What it does

Plumes are delineated daily from FVCOM surface salinity (2002–2023) with an
adaptation of the PLUMES algorithm (Tavora et al., 2023) that uses the **salinity
deficit** relative to the local marine background instead of turbidity. Daily
plume area is summed by basin-to-sea zone (HydroBASINS levels 5–8 extended to the
sea), aggregated to one value per year, and paired with lobster settlement in
the same zone.

Settlement comes from the **American Lobster Settlement Index (ALSI)** survey,
modelled into a continuous annual surface of 6,000 grid cells with **VAST**
(Vector Autoregressive Spatio-Temporal; Thorson, 2019). The app reads that
modelled layer, not the raw ALSI collector counts.

The app ranks every combination of series version × basin level × basin × plume
variable × lag × aggregation by Pearson *r* and by MIC, and links a sortable
table, a basin map and a scatter plot of the real data.

It is a **screening tool**. See *Interpretation caveats* below before reading
anything into a high-ranking combination.

## Running it locally

Requires R (≥ 4.1) and the packages below.

```r
install.packages(c("shiny", "bslib", "shinycssloaders", "DT", "dplyr",
                   "readr", "plotly", "leaflet", "sf", "minerva"))

shiny::runApp("path/to/plume-lobster-settlement")
```

`minerva` is optional. Without it the live MIC badges fall back to the values
stored in the ranking table.

Straight from GitHub, without cloning:

```r
shiny::runGitHub("plume-lobster-settlement", "FelipeBenavidesMz")
```

The app resolves its own folder, so there is nothing to configure and no
`setwd()` anywhere. Launch it with `runApp()` or the RStudio **Run App** button,
not by running `app.R` line by line in the console.

## Files

| File | Contents | Produced by |
|---|---|---|
| `app.R` | UI and server. Control panel at the top for logo size and path markers | — |
| `core_functions_freq.R` | Series construction, aggregation, normalization, metrics | — |
| `grid_search_results.csv` | Full grid search output (MIC, *r*, n, confidence) | pipeline step 05 |
| `grid_search_filtered.rds` | Filtered ranking table read by the app | pipeline step 06 |
| `basin_records_master.csv` | Settlement frequency by zone and year | pipeline step 03 |
| `freq_cell_basin_assignment.csv` | Zone of each VAST cell at every level | pipeline step 03 |
| `basin_plume_area.csv` | Daily plume area by zone and level | pipeline step 04 |
| `plume_days.csv` | Days with model data, to tell "no plume" from "no data" | pipeline step 04 |
| `basin_zones_multilevel_wgs84.gpkg` | Basin-to-sea zones, levels 4–8, WGS84 | pipeline step 02 |
| `plume_domain_wgs84.gpkg` | Outline of the plume model domain | pipeline step 02 |
| `logo/` | Institutional logos | — |

`grid_check_stamp.rds` is written by the app at start-up and is not tracked.

## Interpretation caveats

- **Two models in one series.** Plume areas come from the GOM3 coarse mesh up to
  2016 and the NECOFS fine mesh from 2017. Absolute areas are **not comparable**
  across that boundary: the fine mesh accepts plume seeds about four times more
  often, and averaging the fine salinity onto the coarse nodes does not remove
  the difference, so it is not a mesh-size effect. The default series version is
  z-score within model; points in the scatter are coloured by model.
- **Few years.** At most 22 paired years per combination, so every combination
  sits in the "Low" confidence tier at best.
- **Multiple comparisons.** Hundreds of combinations are scored on ~20 points. A
  high MIC or *r* can appear by chance. Look for patterns that repeat across
  neighbouring basins, levels and lags.
- **Plume area is an indicator**, not a measured cause of larval settlement.

## Data sources

- FVCOM hindcast, Northeast Coastal Ocean Forecast System (SMAST, UMass Dartmouth)
- HydroBASINS North America (Lehner & Grill, 2013)
- American Lobster Settlement Index (ALSI), modelled with VAST (Thorson, 2019)

## Citation

If you use this software, please cite the archived version:

> Benavides-Martínez, I. F., Mills, K., & Portilla-Cabrera, C. V. (2026).
> *LobsterFreq: a river plume and lobster settlement explorer for the Gulf of
> Maine* [Computer software]. Zenodo. https://doi.org/10.5281/zenodo.24661710

The DOI above is the **concept DOI**: it always resolves to the latest version.
To cite a specific release, use its own version DOI, listed on the Zenodo
record. Version 1.0.0 is `10.5281/zenodo.24661711`.

`CITATION.cff` carries the same information in machine-readable form; GitHub
reads it for the *Cite this repository* button.

## License

MIT. See `LICENSE`.

## Acknowledgements

The VAST lobster settlement layer was provided by **Jeff J. Kipp** (Atlantic
States Marine Fisheries Commission).

Developed with the Gulf of Maine Research Institute (GMRI) and Northeastern
University.
