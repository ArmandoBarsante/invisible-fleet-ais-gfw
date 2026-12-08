# The invisible fleet: AIS, GFW and field observations

Data and R code supporting **The ‘invisible’ fleet: evaluating AIS and GFW Sentinel-2 vessel detections to inform speed-related hazard assessment for marine megafauna** (manuscript SRS-D-26-00437).

The study compares in situ surveys (ISS), AIS records and the Global Fishing Watch (GFW) Sentinel-2 vessel-detection product across 20 coastal locations in Destin, St. Petersburg and Sarasota, Florida. The three temporal scales are exact-match, week-centered and whole-study.

## Reproduce the analyses

Download the repository as a ZIP or clone it. Install the packages and system dependencies required by the R packages listed in `dependencies.csv`, then run from the repository directory:

```sh
Rscript 02_scripts/check_integrity.R
Rscript run.R --sensitivity --figures --cloud
```

Run the integrity check **before** regenerating outputs. All analysis entry points use R. Outputs are written to `03_outputs_figures_tables/`; input data and reference results are preserved. The workflow uses local data and requires no AIS or satellite downloads. See [REPRODUCTION.txt](REPRODUCTION.txt) for units, thresholds, table mappings, resampling details and benchmark boundaries.

## Repository structure

| Directory | Contents |
| --- | --- |
| `01_input_data/` | Validated survey data, selected AIS records, optical opportunities, local satellite crops, blinded image-assessment labels and resampling indices |
| `02_scripts/` | R analysis, validation and plotting code |
| `03_outputs_figures_tables/` | Reproduced numerical results and figures |
| `04_documentation/` | Source provenance, reference results and validation records |

The dataset contains 244 surveys and 5,014 linked field vessel observations (4,973 with a field-estimated vessel size class). ISS size classes are based on visually estimated vessel length. AIS size classes use positive AIS-reported vessel length. AIS speed summaries use 99, 9,854 and 74,459 messages at the three respective temporal scales. Survey-level AIS representation uses individual survey buffers and therefore has a different count: 101 messages and 54 MMSI–survey occurrences. Moving AIS representation and speed summaries apply SOG ≥0.5 knots; AIS–GFW scene pairing uses no speed threshold.

## Scope

The package reproduces numerical analyses, local cloud screening and Figures 2–11, S3.1 and selected survey-effort figures. Figure 1 is the original cartographic figure in the manuscript and is not regenerated here. The package does not reproduce upstream GFW detector training/execution, satellite acquisition, or the original download of regional AIS archives. Those acquisition products are external sources. Fixed bootstrap indices reproduce the original reported realizations; statistics are recalculated in R.

The December revision changes interpretation and reporting, not the underlying analytical data or results.


## Data sources and reuse

- AIS: U.S. Marine Cadastre / U.S. Coast Guard.
- GFW Sentinel-2 vessel detections: [2023 v5](https://doi.org/10.5281/zenodo.16364665) and [2024 v6](https://doi.org/10.5281/zenodo.16366408).
- Land–water masks: ESA WorldCover 2021 v200 (water class 80).

© ESA WorldCover project 2021 / Contains modified Copernicus Sentinel data (2021) processed by ESA WorldCover consortium.

Original providers’ attribution requirements and terms apply to their data. This repository does not grant additional rights over third-party products. No additional blanket license is asserted in this release.
