# Blood-Based CRC Screening: Cost-Effectiveness Across Screening Histories

R code for the analyses in *"Cost-Effectiveness of Blood-Based Colorectal Cancer Screening in the US: A Microsimulation Study across Cohorts with Heterogeneous Screening Histories"* (JNCI, [link: TBD]).

The scripts in this repository do not run the microsimulation models themselves. Instead, it:
1. Post-processes outputs from two microsimulation models (CRC-SPIN and MISCAN) into cohort-level cost-effectiveness outcomes (QALYs, life-years, costs, net monetary benefit) across simulation scenarios (e.g., adopting the blood test vs. continued status quo) defined by cohort (55, 65), adherence level (min, max) and microsimulation model (CRC-SPIN, MISCAN).
2. Calculates cohort-level outcomes as a proportion-weighted average of subgroups (previously unscreened people who start blood-based screening and previously screened people who switch to blood-based screening) in comparison to the corresonding status quo.
3. Finds break-even thresholds at which losses in NMB from switching are offset by gains from new screening initation.

## Repository Orientation

```
repository/
├── settings.yml       # Path configuration
├── R/
│   ├── library.R      # Function, dependeicies and package loader
│   ├── fnx/           # All functions needed in data processing and analysis
│   └── scripts/       # All scrits for data processing and analysis
│       ├── 1*.R       # Scripts for processing model runs
│       └── 2*.R       # Scripts for model output analysis
└── README.md          # This documentation
```

## Getting started

1. Clone the repo and open the .Rproj file in RStudio (or set your working directory to the project root).
2. Install required packages. See packages used below.
3. Configure data paths and update the local file paths in the `settings.yml` file. Note: Ensure you have access to the required data--they will be made available upon request, please contact [Mohamed Albirair](mtalbirair@gmail.com).
4. Run the scripts sequentially following the same order as in the repo orientation outlined above. Note: Custom function scripts are categorized into numbered files reflecting order of execution.

Packages used: curl (7.1.0), data.table (1.18.2.1), dplyr (1.2.1), geomtextpath (0.2.0), ggh4x (0.3.1), ggpp (0.6.0), ggpubr (0.6.3), grid (4.6.0), gridExtra (2.3), gtable (0.3.6), here (1.0.2), janitor (2.2.1), knitr (1.51), legendry (0.2.4.9000), magrittr (2.0.5), metR (0.18.3), patchwork (1.3.2), pBrackets (1.0.1), readr (2.2.0), readxl (1.4.5), rlang (1.2.0), rmarkdown (2.31), scales (1.4.0), tidyr (1.3.2), tidyverse (2.0.0), yaml (2.3.12)

## Citation and contact

If you use this code or any of the custom functions, please cite this repo.

Questions? Please, email [Mohamed Albirair](mtalbirair@gmail.com) or use GitHub issues.
