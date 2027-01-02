# Analysis plan

Written after coding was locked and before any forecast was scored. Changes made
later are listed at the end.

This is not a true pre-registration. Reported deaths are public, and we had
already seen some patterns in the forecasts: replacements usually lowered the
median, and narrowed the 90% interval in a little over half of cases. We had not
looked at these by reason.

## Question

Forecasts state likelihood: how probable each outcome is. Reviewers judged
confidence: how far to trust the foundations of a forecast. What did they do when
confidence was low, and did it matter?

**Main question:** when reviewers doubted the foundations of a forecast, did they
choose a more certain (narrower) one?

**Expectations**

1. Replacing a forecast under clear doubt improved its score.
2. Marginal choices made little difference, or did harm.
3. Choices made because of width improved scores mainly through dispersion.
   Choices made because of level did so mainly through over- or underprediction.

## Which decisions

All submissions from 22 February 2021 to 7 March 2022, in states, territories and
the US.

| Group | Decisions | Use |
|---|---|---|
| State choices | 124 | Main analysis |
| US national choices | 6 | Shown separately |
| No usable default (code `no_default`) | 5 | Reported, not analysed as judgement |
| Choice that changed nothing (under 1 death) | 1 | Reported only |
| Near misses with a named alternative | 37 (35 state, 2 US) | Alternative against the default that was kept |
| Near misses without one | 11 | Counted only |
| Median submitted everywhere, 19 and 26 July 2021 | 2 weeks | Shown separately |
| Median submitted everywhere, 12 July 2021 | 1 week | QRA failed; reported only |

- State choices include five hidden by the March 2021 slip (see `README.md`).
- Seven of the 124 have no recorded reason. They count as "not stated" for parts
  A and B, and as neither marginal nor clear.
- "Clear" means not coded as marginal.

## The comparison

Each choice is compared with the **default reviewers were judging against**, using
the values that were or would have been submitted (`finalise()` in
`R/functions.R`). For near misses, the suggested forecast is compared with the
default. All results read the same way: **below 1 means changing the forecast
helped, or would have helped.**

## 1. What changed (no scores)

Averaged over the four weekly horizons, for each decision:

- **Level:** mean of the medians, chosen divided by default.
- **Width in deaths:** mean width of the 50% and 95% intervals, chosen divided by
  default.
- **Width relative to level:** mean of log((upper + 1) / (lower + 1)) for the same
  intervals, chosen minus default.

Ratios add 1 to each side so that zeros can be included. Shown by reason for doubt
(part B) and by what looked wrong (part A).

**Model disagreement.** For each single model, the median *rises* or *falls* if it
changes by at least 10% and at least one death from week 1 to week 4, and is
otherwise *flat*. Where all three are available, they *agree* (all the same),
*partly disagree*, or are *opposed* (one rises and one falls). We report:

- how often reviewers replaced the default in each group
- which direction the QRA, mean, median and submitted forecasts took
- how often each matched the direction of reported deaths, by the same rule

**Ensemble weights.** The weight the default QRA gave case convolution each week,
averaged over quantiles, where saved.

## 2. Scores

- **Score:** weighted interval score (WIS) from 23 quantiles, with
  `scoringutils`, on the natural scale. WIS is the sum of dispersion,
  overprediction and underprediction.
- **Relative WIS:** mean WIS over horizons 1 to 4 for the chosen forecast, divided
  by the same for the default. Shown for every decision, with the geometric mean,
  median and share below 1 for each group.
- **Components:** the difference in each component divided by the default's WIS.
  These sum to relative WIS minus 1.
- **Coverage** of the 50% and 95% intervals, for chosen and default forecasts.
- **No intervals or tests.** These are all the decisions made, not a sample.
- **One simple comparison:** always submitting the median, against the default and
  against what was submitted.

## Reported deaths

- **Main:** the final JHU file. **Beside it:** each week as first reported the
  following Monday.
- Weeks where the reported count is negative are left out for all forecasts.
- Large catch-up reports stay in, because removing them would need a judgement of
  our own.
- If the default scores exactly 0, relative WIS is undefined. These are counted.

## Checks on the results

1. Only statements where the first coder, both blind model runs and, where they
   coded it, the second coder gave the same main reason.
2. The blind model's codes alone (first run).
3. Without 19 April 2021, when other team members chose 19 replacements.
4. Without weeks where the default had to be rebuilt (8 March and 22 November
   2021).

## Supplement

- **Multilevel model** of whether a state's default was replaced: logistic, with
  intercepts for state and week. Predictors, standardised: relative width at week
  4; size of the jump from the last reported week to week 1; size of the change
  from week 1 to week 4; distance of week 4 from a straight-line trend through the
  last four weeks as then reported (log scale, on log(x + 1)); and model
  disagreement. Only weeks when the QRA was the default and choices were made state
  by state.
- **Log scale:** WIS of log(x + 0.01), and log(x + 1) as a check.
- **First-reported deaths:** all main results.
- **All reviewed forecasts,** counting untouched ones as 1.
- **Each model's** WIS relative to the QRA, and coverage.
- **Earlier submissions,** June 2020 to 15 February 2021: WIS and coverage of what
  was submitted, with no comparison to a default.

## Changes to this plan

Nothing planned was dropped or redefined. The first draft added these after seeing the
scores:

- Results without the 14 state choices whose default had a mean WIS above 1,000,
  because these dominate the geometric mean.
- Doubt about a model split into choices before and after 1 July 2021, because
  results differed sharply between the two.
- How often case convolution had the right direction where it was the doubted model.
- The number of separate statements and weeks behind each reason, because one
  statement can cover up to 14 choices.

The second draft changed the focus from which reasons for doubt to trust, which these
data are too few to answer, to what the models assumed. It added:

- Performance of every model against the Hub's baseline and ensemble, including a
  multilevel model of log WIS (`R/05-performance.R`).
- Whether recent deaths and cases were later revised where we swapped
  (`R/05-revisions.R`).
- A fuller model of what prompted a swap. The planned model treated relative width as a
  straight line, but swaps were more common at both ends of it. States with more deaths
  were also swapped more and have narrower forecasts, so it adds the number of recent
  deaths and compares the narrowest and widest quarters with the middle half. The planned
  model is in the supplement.
- Results by reason for doubt moved to the supplement.
- How the models evolved, from the source repository's git history (`R/00-get-history.R`,
  `R/06-history.R`).
- An error in the Rt model from 7 June 2021, and what it did to its forecasts
  (`R/05-rt-turning.R`). Performance by agreement between models is now also shown
  before and after this date.

The fourth draft returned to this plan's main question: what reviewers did when confidence was low.
It added, all after seeing scores (`R/05-confidence.R`):

- The weights the QRA gave each model, against the forecasts reviewers chose.
- One sign for each of PHIA's three reasons for low confidence, for every forecast, and whether
  forecasts with that sign scored worse. Each sign uses a definition already in the paper. An
  earlier trial with a looser definition of faulty data suggested that counting signs might work as a
  confidence rating. With these definitions it did not.
- The chance each forecast gave to more deaths in four weeks, in the words of PHIA's yardstick,
  before and after a swap.
- Averaging the default with the chosen forecast, and keeping the three models as separate
  possibilities.
- Performance and the model of what prompted a swap moved to the supplement.

The fifth draft asks when we overruled the default and whether it helped. The fourth draft's additions
moved to the supplement, and the model of what prompted a swap moved back to the paper. It added, all
after seeing scores (`R/05-detection-correction.R`, then called `R/05-spotting.R`):

- Whether the defaults we swapped scored worse than the ones we kept, relative to the Hub ensemble
  (*spotting*).
- Whether the forecast we chose scored better than our median (*choosing*). Comparing our choices with
  submitting the median everywhere was already planned.
- What we would have scored by keeping our flags and always replacing with the median, and by flagging
  with simple rules instead: the steepest forecasts, those furthest from the median, or those where
  our models were opposed. No others were tried.
- Swaps made when the median was the default. The comparison of every model (Table S1) leaves out the
  11 swaps where case convolution was missing. Five of these had defaults with a WIS over 1,000 after the QRA
  stopped, including Florida on 28 February 2022, where the swap doubled the error. The paper now gives our
  overall performance over all state forecasts, which is slightly worse than on the smaller set.

The sixth draft uses three steps from human factors: detecting a problem, explaining it and correcting it. They
replace *spotting* and *choosing*. It added, all after seeing scores (`R/05-options.R`):

- How each option tended to miss: too high or too low, by whether deaths then rose or fell by more than 10%.
- Whether the defaults we swapped were too high or too low.
- Whether replacements moved the right way, crossed to the other side, and ended closer to reported deaths.
- With hindsight, how often any option would have beaten the default.
- How the model we doubted most scored against our replacements.
- What messages said was wrong with the default, and whether it was. This uses part A of the codebook, with *level*
  split into too high and too low. Two coders did this separately, knowing the results, and agreed on
  all 23. Results are the same without the two least
  explicit messages (S30 and S31).
- We also looked at whether replacements were closer than the default to a continuation of the last four weeks'
  trend. They were in 93 of 110 swaps, but so was our median, so this says nothing about how we chose. It is not in
  the paper.

## An earlier plan

One author wrote a [plan for evaluating the same forecasts](https://github.com/epiforecasts/covid-us-forecasts/blob/evaluation/cuf-evaluation-handoff.md)
in June 2026. It differs from this one in making the log scale
(x + 1) primary, with the natural scale as a check. This plan set the natural scale as primary
before any forecast was scored. Both are reported.
