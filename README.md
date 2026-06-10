# BLS Workforce Analysis

Editorial data visualization exploring gender pay gaps and workforce composition in the US, using Bureau of Labor Statistics data. The output is a four-panel poster called "A divided workforce."

## Charts

1. Earnings gap over time by gender
2. Pay parity by race
3. Female share of employment by sector
4. Slope change in representation

Built entirely in R with ggplot2, patchwork, and ggrepel. The focus was on editorial design — clean layout, consistent type hierarchy, and charts that communicate a clear story without needing captions to explain them.

## Output

The final poster is in `poster_story_supercool.png` / `.pdf`.

## Run

```r
install.packages(c("tidyverse", "scales", "forcats", "ggrepel", "patchwork", "cowplot"))
# Load data
load("04_bls.RData")
# Run
source("Code Poster.R")
```
