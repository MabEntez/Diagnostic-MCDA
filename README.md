# What makes a good diagnostic tool: MCDA

Data and analysis code for *"What makes a good diagnostic tool: an
elicitation using a Multi-Criteria Decision Analysis framework"*.

Preferences were elicited at an online workshop on 10 October 2024, run
under Set of Activities 12, *Better Tools for Diagnosis* (BETO), of the
European Partnership on Animal Health and Welfare. Nine groups each
distributed 20 points across six criteria and scored five ordered option
levels per criterion from 0 to 100.

## Layout

```
├── data/            consolidated, de-identified group-level data
├── data-raw/        raw answer sheets and original consolidation workbook
├── R/
│   ├── functions.R                 shared helpers
│   ├── 00_build_consolidated.R     raw answer sheets -> data/
│   ├── 01_descriptive_analysis.R   weights, option scores, figures, Supp. Table 2
├── shiny/           interactive diagnostic comparison app
└── outputs/         generated figures and tables (not tracked)
```

## Requirements

R 4.1 or later, with `ggplot2` (3.4.0 or later, for `linewidth`), `readxl` and
`shiny`:

```r
install.packages(c("ggplot2", "readxl", "shiny"))
```

`01_descriptive_analysis.R` writes TIFF files, which needs a working bitmap
device. If `ggsave` reports "unable to start device" on a headless machine,
check `capabilities("tiff")`.

## Citation and reuse

Please cite the paper when reusing the data or code. Without a licence
file, default copyright applies and others cannot legally reuse this
repository, so add one before release.
