# Data Analysis with R

**Shun Okada · Teachers College · Fall 2026**

How did resting EEG power change after bright light treatment? Did participants with higher power before treatment also tend to have higher power afterward?

These four assignments explore those questions using the EEG data published by [Teicher et al. (2023)](https://doi.org/10.1371/journal.pone.0273269). The analysis pairs recordings from 20 participants across eight combinations of frequency band (alpha or beta), region (frontal or occipital), and eye condition (open or closed).

## Assignments

| Assignment | Analysis | R script | R Markdown |
| --- | --- | --- | --- |
| 1 · Data preparation | Join the two recordings, average electrode power by region, and reshape the data. | [Script](Assignment1.R) | [Report](Assignment1.Rmd) |
| 2 · Descriptive statistics | Summarize EEG power and LED use in APA-style tables. | [Script](Assignment2.R) | [Report](Assignment2.Rmd) |
| 3 · Table validation | Build a combined table and check selected statistics by hand. | [Script](Assignment3.R) | — |
| 4 · Visualization | Compare changes in power, LED use, and pre–post correlations. | [Script](Assignment4.R) | [Report](Assignment4.Rmd) |

## Figures

![Individual changes in EEG power across eight conditions, plotted as log2 ratios of post-treatment to pre-treatment power.](assignment4-figures/figure-1.png)

Zero marks no change. A value of +1 means power doubled, and −1 means it halved. The direction of change varied across participants, even within a single condition.

[LED use by direction of change](assignment4-figures/figure-2.png) · [Pre- and post-treatment correlations](assignment4-figures/figure-3.png)

## Run the analysis

Open R in the repository root. Install the packages once.

```r
install.packages(c("tidyverse", "rempsyc", "flextable", "officer",
                   "ggh4x", "knitr", "rmarkdown"))
```

Run Assignment 1 first. It downloads the two CSV files from PLOS on the first run and creates `data/Long_Data.csv`. The other scripts each read that file independently.

```r
source("Assignment1.R")
source("Assignment2.R")
source("Assignment3.R")
source("Assignment4.R")
```

In an interactive session, Assignments 2 and 3 open Word previews of the tables. Assignment 4 plots the figures. To read the reports with their results, use **Knit** in RStudio or run the following with Pandoc installed.

```r
rmarkdown::render("Assignment1.Rmd")
rmarkdown::render("Assignment2.Rmd")
rmarkdown::render("Assignment4.Rmd")
```

The last report uses the three saved figures in `assignment4-figures/`. The tests in that report are exploratory, with unadjusted p-values.

## Data source

Teicher, M. H., Bolger, E., Garcia, L. C. H., Hafezi, P., Weiser, L. P., McGreenery, C. E., Khan, A., & Ohashi, K. (2023). Bright light therapy and early morning attention, mathematical performance, electroencephalography and brain connectivity in adolescents with morning sleepiness. *PLOS ONE, 18*(8), e0273269. https://doi.org/10.1371/journal.pone.0273269

The EEG recordings come from [S6 Data, eyes open](https://doi.org/10.1371/journal.pone.0273269.s007) and [S7 Data, eyes closed](https://doi.org/10.1371/journal.pone.0273269.s008).

To run offline, save S6 as `data/EEGOPEN.csv` and S7 as `data/EEGCLOSED.csv` before running Assignment 1. The CSV files stay local.
