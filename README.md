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
│   ├── 02_verify_consolidation.R   check of the original consolidation workbook
│   └── 03_build_presets.R          example diagnostics -> shiny/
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

## Running the analysis

To run every step in order, from any folder:

```sh
Rscript run_all.R                     # or, in R: source("run_all.R")
```

To run the steps one at a time:

```sh
Rscript R/00_build_consolidated.R     # build data/ from the answer sheets
Rscript R/01_descriptive_analysis.R   # figures and Supplementary Table 2
Rscript R/02_verify_consolidation.R   # check the original workbook
Rscript R/03_build_presets.R          # example diagnostics for the app
```

Each script moves to this folder itself, so it can be started from a parent
folder, with `source()`, or line by line in RStudio or VS Code.

`00_build_consolidated.R` rewrites `data/BETO_MCDA_consolidated.csv` and
lists any rows that differ from the existing file. On an unmodified copy of
the repository it should list none.

`02_verify_consolidation.R` compares the original hand-consolidated
workbook in `data-raw/` with the answer sheets. It lists seven
Speed/Timeliness cells that only a complement (100 - x) explains; that is
the expected output. The analysis itself uses `data/`, not that workbook.

Intervals are 95% bootstrap percentile intervals with the group as the
resampling unit (n = 9). With nine groups there are only choose(17, 8) =
24,310 distinct resamples, so `01_descriptive_analysis.R` enumerates them
all. The intervals therefore have no Monte Carlo error and do not depend on
a seed. Setting `METHOD <- "mc"` uses 1,000 random resamples instead; the
two agree to within about half a point on the weights and two points on the
option scores.

## Method notes

The resampling unit is the group (n = 9), the level at which preferences
were elicited. With nine units the intervals are wide, and they describe
spread between groups, not between individual participants.

Options 1 and 5 were pre-filled at 0 and 100, so their values are fixed by
design.

The Speed/Timeliness options were printed from most to least desirable,
the opposite of the other five criteria. Their order is reversed during
consolidation so that all six criteria run from least to most desirable.

One group did not use the anchors on Cost, Ease of Testing and Generality.
Their scores for those criteria are rescaled linearly onto 0-100.

Option levels are numbered in ascending order of mean score, so the numbers
differ from those on the answer sheets. `outputs/option_order_map.csv`
gives the mapping.

## The app

```r
shiny::runApp("shiny")
```

Pick up to two diagnostics to compare, or describe your own: choose a
custom slot and pick, for each criterion, the option description that fits
the diagnostic best. For each group, the app looks up the value of the
chosen options and weights them by that group's criterion weights to give a
total. It then bootstraps the mean total across groups, resampling all nine
groups with replacement in each replicate, as in the paper. The interval is
the uncertainty in the mean score.

The app includes six example diagnostics described by BETO partners:
Kato-Katz, POC-CCA, PCR, LAMP, Sanger sequencing and MinION sequencing.
Each is one partner's description of one test and is meant as an
illustration. They are stored in `shiny/diagnostics_presets.csv`, with one
row per diagnostic and one column per criterion. Values are option levels
1-5, numbered as in Table 1 of the paper; the wording of each level is in
`data/option_descriptions.csv`. To add a diagnostic, add a row.

`R/03_build_presets.R` builds the examples from the partners' workbook. It
picks the diagnostics listed in `EXAMPLES` at the top of the script and
matches each description to `data/option_descriptions.csv`, stopping if any
description does not match. The partner workbook is not in this
repository; without it the script leaves the existing presets unchanged.

## Citation and reuse

Please cite the paper when reusing the data or code. Without a licence
file, default copyright applies and others cannot legally reuse this
repository, so add one before release.
