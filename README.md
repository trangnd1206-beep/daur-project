# School Social Index and apartment prices in North Rhine-Westphalia

**Research question.** How is the School Social Index (SSI) of the nearest elementary
school associated with asking prices per square metre of family-sized apartments
(3 or more rooms, at least 60 sqm) located within 2 km of the school in North Rhine-Westphalia?

Course project for *Data Analysis Using R*.

## Data

| File | Content | Source |
|---|---|---|
| `CampusFile_WK_2022.csv` | Apartments for sale, 2022 cross-section | RWI-GEO-RED campus file (ImmobilienScout24) |
| `CampusFile_WM_2022.csv` | Apartments for rent, 2022 (robustness) | RWI-GEO-RED campus file |
| `CampusFile_HK_2022.csv` | Houses for sale, 2022 (donut design) | RWI-GEO-RED campus file |
| `school_data/distance_to_schools.csv` | Distance from each 1 km grid cell centre to its two nearest schools of each type | Course material |
| `school_data/2022_social_index.csv` | Sozialindexstufe 2022 (1 = least, 9 = most challenging) | Schulministerium NRW |
| `school_data/school_data.xlsx`, `number_pupils.xlsx`, `keys.xlsx` | School characteristics and code lists | Schulministerium NRW |
| `panel/CampusFile_HK_cities.csv` | Houses for sale, 15 large cities, 2007 to 2022 (extension) | RWI-GEO-RED campus file |

The data are **not** included in this repository (licence and size). Copy them into
`data/raw/` so that the folder looks like this:

```
data/raw/
├── CampusFile_WK_2022.csv
├── CampusFile_WM_2022.csv
├── CampusFile_HK_2022.csv
├── school_data/        (all school files)
└── panel/              (panel files)
```

## How to run

1. Open `daur-project.Rproj` in RStudio.
2. Install the packages once:
   `install.packages(c("here", "dplyr", "tidyr", "readr", "readxl", "ggplot2", "scales", "estimatr", "broom", "knitr", "rmarkdown"))`
3. Run the scripts in order (each one sources `00_setup.R`):

| Script | What it does | Output |
|---|---|---|
| `R/00_setup.R` | Packages, paths, settings | |
| `R/01_build_data.R` | Builds the analysis sample (apartments for sale) | `data/processed/apartments_ssi.rds`, `output/tables/sample_flow.csv` |
| `R/01b_build_rent_data.R` | Same sample for apartments for rent (robustness) | `data/processed/rentals_ssi.rds` |
| `R/02_descriptives.R` | Summary tables, charts and data diagnostics | `output/tables/tab1-3_*.csv`, `tab_diag_*.csv`, `output/figures/fig1-5_*.png` |
| `R/03_regressions.R` | Binary above/below-median comparison, pooled vs. family-sized, per-level regressions, robustness | `output/tables/tab4a_*`, `tab4b_*`, `tab4-6_*`, `output/figures/fig6_*.png` |
| `R/03b_donut_design.R` | Apartments within 0.5 km only; donut design for houses for sale (near vs. far from the same school) | `output/tables/tab8_near_apartments.*`, `tab9*_donut_houses.*`, `output/figures/fig9_donut_houses.png` |
| `R/04_panel_extension.R` | Houses 2007-2022: has the SSI gap changed over time? | `output/tables/tab7*`, `output/figures/fig7-8_*.png` |
| `slides/presentation.Rmd` | Slide deck, built from the outputs above | `slides/presentation.pptx` (Knit in RStudio) |

## Specification

- **Binary SSI (main result):** `high_ssi_mun` = the nearest primary school's SSI is above
  the median SSI of **all indexed primary schools in NRW located in the same municipality**
  (not only schools that appear in the housing sample). Robustness: the same with the
  district (Kreis) median.
- **Fixed effects:** municipality (`gid2019`) and listing month.
- **Standard errors:** clustered by nearest primary school (`school_ID`).
- Then the SSI as a number (1 to 9), the pooled sample (all apartment sizes) next to the
  family-sized sample (no formal difference test), and apartments within 0.5 km only.
- **Donut design (houses for sale 2022):** houses within 0.5 km vs. 1 to 3 km from the
  same school, school fixed effects, interaction with high SSI. Apartments are too
  concentrated near schools for this (only about 2% are more than 2 km away).

## Main results

| | Estimate |
|---|---|
| Above municipal median, controls + municipality & month FE | **−7.3%** |
| Above district median instead | −7.5% |
| Pooled sample, all apartment sizes | −7.0% |
| Apartments within 0.5 km only | −12.3% |
| Per SSI level (family-sized) | −3.1% |
| Houses, donut: near x high SSI | +2.7% (not significant) |

Apartments near above-median SSI schools are clearly cheaper within the same
municipality. In the house donut design, being close to a high-SSI school is not
associated with an extra price drop compared with houses farther from the same school,
which suggests that much of the gap reflects the neighbourhood rather than the school.
For houses in four large NRW cities, the gap has been stable over 2007 to 2022.

## Sample construction (`R/01_build_data.R`)

1. Apartments for sale in NRW. **Family-sized** means at least 3 rooms (a living room
   plus two bedrooms, so there is a room for a child) and at least 60 sqm (drops small
   "3-room" flats with very small rooms); this filter is applied last so the pooled
   sample can be shown too. A robustness check uses 75 sqm or more.
2. Listings flagged by ImmobilienScout24 as duplicates of each other are reduced to the latest ad.
3. Listings with an anonymised grid cell are dropped (no location known).
4. Each listing is linked, via its 1 km grid cell, to the nearest elementary school
   (Grundschule). Distance is measured from the grid cell centre to the school.
5. The school's 2022 SSI is merged in; schools without a valid index are dropped. The
   school is flagged "high SSI" if its SSI is above the median of all indexed elementary
   schools in its municipality (and, separately, its district).
6. Price per sqm is trimmed at the 1st and 99th percentile.
7. Nearest elementary school within 2 km (pooled sample, all apartment sizes).
8. Family-sized only (main sample).

**Known limitations**

- **Neighbourhood confounding.** There are no socio-economic controls at a fine
  geographic level. If schools with a high SSI are in disadvantaged neighbourhoods, the
  estimates partly reflect the neighbourhood rather than the school. The data only
  contain listing-level controls. Municipality fixed effects and the donut design only
  partly address this, so results are associations, not causal effects.
- **Sale vs. rent.** Apartments offered for sale and for rent differ systematically
  (location, size, quality, buyers vs. tenants), so the rent estimate is not directly
  comparable with the sale estimate.

- The 2022 SSI file has no values for any elementary school in the Cologne
  government district (Bezirksregierung Köln, incl. Cologne, Bonn, Aachen). These
  listings cannot be used.
- Location is only known at the 1 km grid level, so "within 2 km" and "nearest school"
  refer to the grid cell centre, not the exact address.
- Asking prices, not transaction prices.
