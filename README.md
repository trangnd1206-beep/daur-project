# School Social Index and apartment prices in North Rhine-Westphalia

**Research question.** How is the School Social Index (SSI) of the nearest elementary
school associated with asking prices per square metre of family-sized apartments
(3 or more rooms) located within 2 km of the school in North Rhine-Westphalia?

Course project for *Data Analysis Using R*.

## Data

| File | Content | Source |
|---|---|---|
| `CampusFile_WK_2022.csv` | Apartments for sale, 2022 cross-section | RWI-GEO-RED campus file (ImmobilienScout24) |
| `CampusFile_WM_2022.csv` | Apartments for rent, 2022 (robustness) | RWI-GEO-RED campus file |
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
| `R/02_descriptives.R` | Summary tables and charts | `output/tables/tab1-3_*.csv`, `output/figures/fig1-5_*.png` |
| `R/03_regressions.R` | Main regressions, SSI levels, robustness checks | `output/tables/tab4-6_*`, `output/figures/fig6_*.png` |
| `R/04_panel_extension.R` | Houses 2007-2022: has the SSI gap changed over time? | `output/tables/tab7*`, `output/figures/fig7-8_*.png` |
| `slides/presentation.Rmd` | Slide deck, built from the outputs above | `slides/presentation.pptx` (Knit in RStudio) |

## Main results

| | % price per sqm per SSI level |
|---|---|
| No controls | -6.8% |
| + apartment controls | -4.8% |
| + municipality and month fixed effects (preferred) | **-3.1%** |

Compared with apartments near an SSI 1 school, apartments near an SSI 7 school are
about 17% cheaper per sqm (same municipality, similar apartment). The result holds
for a 1 km radius, outside the big cities, with school size as a control, using
the average SSI of the two nearest schools, and for rents (-1.1%). For houses in
Dortmund, Duisburg, Duesseldorf and Essen, the gap has been stable at about
-5% per SSI level between 2007 and 2022. All estimates are significant at 1%;
standard errors are clustered by school. These are associations, not causal effects.

## Sample construction (`R/01_build_data.R`)

1. Apartments for sale in NRW with 3 or more rooms.
2. Listings flagged by ImmobilienScout24 as duplicates of each other are reduced to the latest ad.
3. Listings with an anonymised grid cell are dropped (no location known).
4. Each listing is linked, via its 1 km grid cell, to the nearest elementary school
   (Grundschule). Distance is measured from the grid cell centre to the school.
5. Only listings whose nearest elementary school is within 2 km are kept.
6. The school's 2022 SSI is merged in; schools without a valid index are dropped.
7. Price per sqm is trimmed at the 1st and 99th percentile.

**Known limitations**

- The 2022 SSI file has no values for any elementary school in the Cologne
  government district (Bezirksregierung Köln, incl. Cologne, Bonn, Aachen). These
  listings cannot be used.
- Location is only known at the 1 km grid level, so "within 2 km" and "nearest school"
  refer to the grid cell centre, not the exact address.
- Asking prices, not transaction prices.
