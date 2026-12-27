# Human judgement in selecting COVID-19 forecasts

From 22 February 2021 to 7 March 2022, a small team reviewed automated forecasts
of weekly COVID-19 deaths in the US before submitting them to the
[US COVID-19 Forecast Hub](https://github.com/reichlab/covid19-forecast-hub).
Each week they could replace the default forecast in any state. This repository
looks at what those choices show the team valued in a forecast, and whether they
mattered.

**Status: in progress.** Decisions are rebuilt and reasons are coded. The
[analysis plan](analysis-plan.md) was written before any forecast was scored.

## Contents

| File | What it does |
|---|---|
| `R/00-get-forecasts.R` | Collects candidate and submitted forecasts from [covid-us-forecasts](https://github.com/epiforecasts/covid-us-forecasts) |
| `R/01-decisions.R` | Works out the default and the choice for every state and week |
| `R/check-hub.R` | Checks submitted forecasts against the Hub's copy |
| `R/02-truth.R` | Weekly deaths from JHU, first reported and latest |
| `R/coding-agreement.R` | Agreement between the coders |
| `codebook.md` | How reviewers' reasons were coded |
| `analysis-plan.md` | Definitions and comparisons |
| `data/decisions.csv` | One row per state and week |
| `data/codes.csv` | Final codes for each statement |
| `data/reviewed.csv` | Which decisions each statement covers |

## Rebuild

```r
renv::restore()
source("R/01-decisions.R")
```

`R/00-get-forecasts.R` is only needed to recreate `data/forecasts.csv.gz`, and
downloads about 1 GB.

## Types of decision

| Type | Meaning |
|---|---|
| `default kept` | The default was submitted |
| `replaced` | Another forecast was chosen |
| `all states changed` | The median was submitted for nearly every state (July 2021) |
| `slip` | Reviewers were judging against the QRA, but the script submitted the median (22 and 29 March 2021) |
| `replaced, hidden by slip` | Reviewers chose the median in those two weeks, so the choice made no difference to the file |
