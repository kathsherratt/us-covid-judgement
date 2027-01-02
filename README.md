# Human judgement in selecting COVID-19 forecasts

From 22 February 2021 to 7 March 2022, a small team reviewed automated forecasts
of weekly COVID-19 deaths in the US before submitting them to the
[US COVID-19 Forecast Hub](https://github.com/reichlab/covid19-forecast-hub).
Each week they could replace the default forecast in any state. This repository
looks at how well the forecasts did, what prompted a change, and whether it helped.

**Status: sixth draft.** The [paper](paper/paper.qmd) is drafted in bullet points. The
[analysis plan](analysis-plan.md) was written before any forecast was scored, and lists
what was added afterwards.

## Contents

| File | What it does |
|---|---|
| `R/00-get-forecasts.R` | Collects candidate and submitted forecasts from [covid-us-forecasts](https://github.com/epiforecasts/covid-us-forecasts) |
| `R/00-get-history.R` | When each model's code changed, from its git history |
| `R/01-decisions.R` | Works out the default and the choice for every state and week |
| `R/check-hub.R` | Checks submitted forecasts against the Hub's copy |
| `R/02-truth.R` | Weekly deaths from JHU, first reported and latest, and cases as seen each week |
| `R/02-hub.R` | Forecasts from the Hub's baseline and ensemble |
| `R/coding-agreement.R` | Agreement between the coders |
| `R/comparisons.R` | Pairs each choice, or near miss, with its default |
| `R/03-changes.R` | How level, width and direction changed |
| `R/04-score.R` | Scores and relative WIS |
| `R/05-performance.R` | Performance of every model against the Hub's baseline and ensemble |
| `R/05-supplement.R` | What prompted a swap, checks and other supplementary analyses |
| `R/05-revisions.R` | Whether the data behind a swap were later revised |
| `R/05-detection-correction.R` | Whether we swapped the right forecasts, and selected good replacements |
| `R/05-options.R` | How each model tended to miss, and which misses we caught and corrected |
| `R/05-confidence.R` | Reasons for low confidence, weights, likelihood in words, and alternatives to swapping |
| `R/05-rt-turning.R` | An error in the Rt model, and what it did to its forecasts |
| `R/06-figures.R` | Figures |
| `R/06-history.R` | Figure of how the models evolved |
| `paper/` | Draft paper and supplement |
| `codebook.md` | How reviewers' reasons were coded |
| `analysis-plan.md` | Definitions and comparisons |
| `data/decisions.csv` | One row per state and week |
| `data/codes.csv` | Final codes for each statement |
| `data/codes-direction.csv` | Whether each message about the level of a forecast said it was too high or too low, from both coders |
| `data/reviewed.csv` | Which decisions each statement covers |

## Rebuild

```r
renv::restore()
for (f in c("01-decisions", "03-changes", "04-score", "05-supplement",
            "05-performance", "05-revisions", "05-rt-turning", "05-confidence",
            "05-detection-correction", "05-options", "06-figures", "06-history")) {
  system2("Rscript", sprintf("R/%s.R", f))
}
rmarkdown::render("paper/paper.qmd")
rmarkdown::render("paper/supplement.qmd")
```

`R/02-truth.R` and `R/02-hub.R` download JHU's and the Hub's files again. They are only
needed to recreate the deaths, cases and Hub forecasts in `data/`. Set `COVID_US_FORECASTS` to a copy of
[covid-us-forecasts](https://github.com/epiforecasts/covid-us-forecasts) to recreate the
ensemble weights and the scores of earlier submissions.

`R/00-get-forecasts.R` is only needed to recreate `data/forecasts.csv.gz`, and
downloads about 1 GB. `R/00-get-history.R` is only needed to recreate `data/history-*.csv`.

## Types of decision

| Type | Meaning |
|---|---|
| `default kept` | The default was submitted |
| `replaced` | Another forecast was chosen |
| `all states changed` | The median was submitted for nearly every state (July 2021) |
| `slip` | Reviewers were judging against the QRA, but the script submitted the median (22 and 29 March 2021) |
| `replaced, hidden by slip` | Reviewers chose the median in those two weeks, so the choice made no difference to the file |
