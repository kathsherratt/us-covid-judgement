# Codebook: why reviewers doubted a forecast

**Status: version 2, frozen** after one round of coding, and before any scoring.
See the [practice round](#practice-round), [round one](#round-one) and
[round two](#round-two-and-final-codes).

## Framework

The UK Professional Head of Intelligence Assessment (PHIA) separates
[two aspects of uncertainty](https://www.gov.uk/government/publications/explaining-uncertainty-in-uk-intelligence-assessment/explaining-uncertainty-in-uk-intelligence-assessment):

- **Likelihood:** how probable something is.
- **Confidence:** how sound and stable the foundations of that judgement are.

A forecast distribution states likelihood. Part A codes what looked wrong with
that statement. Part B codes why the reviewer lacked confidence in it, using
PHIA's three factors.

The team did not use PHIA at the time. These codes say *why* confidence was low.
They are not PHIA ratings of high, moderate or low confidence.

## What is coded

One **statement**: a passage in which reviewers give a reason, with its date and
the states it covers. The codes then apply to every decision the statement
covers. Statements come from the team's private discussions and are not published.

A **near miss** is a named state where someone suggested a change, or voiced
doubt about the forecast, but the default was kept.

## A. What looked unbelievable?

More than one can apply.

| Code | Use when the words say | Invented example |
|---|---|---|
| `level` | The forecast is too high, too low, far from the data, the wrong trend or too steep | "Drops to zero in two weeks, no way" |
| `wide` | Uncertainty is too large | "The ribbon fills the whole plot" |
| `narrow` | Uncertainty is too small | "Far too sure of itself" |
| `none` | Only general words | "This one looks strange" |

### Which way was the level wrong?

Added in December 2026, after the forecasts had been scored, for the statements coded `level`. The codes are in
`data/codes-direction.csv`. Each coder worked separately, without
seeing the other's codes, and they agreed on all 23. Both had seen the results, and the second coder saw the
definitions below beside each message.

| Code | Use when the words say | Invented example |
|---|---|---|
| `too high` | The forecast, or the model behind it, is too high, rises too fast, or rises for no reason | "Where is all that growth coming from?" |
| `too low` | It is too low, too hopeful, falls too fast, or misses a rise in the data | "Deaths won't vanish by June" |
| `neither` | It is far from the data, or has the wrong trend, without saying which way | "Nowhere near the last few weeks" |

## B. Why was it doubted?

One main code, and one second code if needed.

| Code | Use when the words point to | Invented example |
|---|---|---|
| `information` | Faulty data: spikes, backlogs, missing or revised reports, in cases or deaths | "They added 300 old deaths on Tuesday" |
| `rigour` | Doubt about a model behind the default, or about how an ensemble was weighted or run. This can be a fault or only an opinion | "I don't trust the growth model here" |
| `volatility` | The epidemic: cases and deaths diverging, models pulling apart, vaccination, a turning point | "Cases are up but deaths are still falling" |
| `none` | No cause given | "I'd swap this one" |

## Model doubted

Always recorded, whatever the code in part B: `qra`, `median`, `mean`, `rt`,
`timeseries` or `convolution`. More than one can apply.

- Record the most specific model the message doubts. If an ensemble is said to
  lean too heavily on one model, record that model and not the ensemble.
- If no model is singled out, record the default for that week.

## C. Was the doubt marginal?

`yes` if the message calls the doubt or the change an opinion, subjective, a
judgement call, marginal, minor, or fine to leave, or if reviewers disagreed
about whether to change. This holds even alongside strong wording. Otherwise `no`.

## Flag: no usable default

The default failed to run or gave zeros. These are reported separately, because
replacing them was not a judgement about a forecast.

## Rules

1. Code only what the words say. Do not infer from the plot, or from what
   happened next.
2. If a message gives a chain of causes, the main code is whatever set the others
   off, not whatever is mentioned first. Bad data that upsets a model is
   `information`, with `rigour` second.
3. Cases and deaths moving in different directions is always `volatility`. So are
   models pulling in different directions. If one model is also blamed, `rigour`
   is second.
4. If one model is singled out as out of line with the rest, that is `rigour`
   and not `volatility`.
5. Saying only that the default looks wrong is `none`: part A already records
   that. `rigour` needs the message to point behind the default, to a model that
   feeds it or to how it was weighted or run.
6. Models disagreeing with each other is not enough for `level`. The message must
   say how the default, or a model singled out as the problem, was off.
7. "Too optimistic" or "too pessimistic" is `level`. `narrow` needs words about
   uncertainty.
8. Words such as "wild", "mad" or "way off" count for part A only if the message
   says what was wild.
9. A near miss is not automatically marginal. Code the wording.

Agreement between coders is measured on part A, the main code in part B, the
model doubted, and part C. Second codes are descriptive only.

## Practice round

Two coders separately coded five statements with the draft codebook. These, and
four others already discussed between the coders, are left out of the agreement
figures.

| Part | Exact matches |
|---|---|
| A. What looked unbelievable | 3 of 5 |
| B. Main reason for doubt | 3 of 5 |
| C. Strength | 5 of 5 |

The differences led to clearer rules on chains of causes, on cases and deaths
diverging, on naming a cause, and on "too optimistic".

## Round one

The first coder and a blind language model coded all statements with version 1.
The second coder coded a random 20. In version 1, `rigour` needed a named fault,
part C was `clear`, `marginal` or `unclear`, and the model doubted was not
recorded.

| Part, first and second coder | Exact matches | Kappa |
|---|---|---|
| A. What looked unbelievable | 15 of 20 | 0.57 |
| B. Main reason for doubt | 15 of 20 | 0.67 |
| C. Strength | 7 of 20 | 0.09 |

Version 2 changes the meaning of `rigour`, records the model doubted, codes
models pulling apart as `volatility`, tightens `level`, and reduces part C to
marginal or not. Everything is then recoded, and the second coder codes new
statements. All pairs of coders are in `data/coding-agreement-round1.csv`.

## Round two and final codes

The second coder coded 12 new statements with version 2, drawn at random across
the first coder's reasons and marginal codes.

| Part, first and second coder | Exact matches | Kappa |
|---|---|---|
| A. What looked unbelievable | 12 of 12 | 1.00 |
| B. Main reason for doubt | 8 of 12 | 0.56 |
| C. Marginal | 11 of 12 | 0.83 |
| Model doubted | 6 of 12 | 0.27 |

- **Departure from the plan.** We had planned another round for any part below
  0.6. We stopped here, because two of the four disagreements on part B were
  messages with two causes, ranked differently.
- **Model doubted** is reduced to the single models named (Rt, timeseries, case
  convolution). Several mismatches were only about whether to record the default
  as well, and the default is doubted by definition. This gives 9 of 12.
- **Settling.** The second coder settled 18 remaining disagreements across 14
  statements, knowing how each coder had answered. These are in
  `data/codes-settled.csv`. Differences already decided by a rule in version 2
  followed that rule.
- **Final codes** are in `data/codes.csv`. All original codes are kept.
- `data/reviewed.csv` links each statement to the decisions it covers.
