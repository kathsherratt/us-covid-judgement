# Codebook: why reviewers doubted a forecast

**Status: frozen** after practice coding on five statements, and before any scoring.
See [practice round](#practice-round).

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
| `level` | Too high, too low, far from the data, wrong trend, too steep | "Drops to zero in two weeks, no way" |
| `wide` | Uncertainty is too large | "The ribbon fills the whole plot" |
| `narrow` | Uncertainty is too small | "Far too sure of itself" |
| `none` | Only general words | "This one looks strange" |

## B. Why was it doubted?

One main code, and one second code if needed.

| Code | Use when the words point to | Invented example |
|---|---|---|
| `information` | The data: spikes, backlogs, missing or revised reports, in cases or deaths | "They added 300 old deaths on Tuesday" |
| `rigour` | The model or ensemble: poor weights, known instability, a missing part | "This model always overshoots" |
| `volatility` | The epidemic: cases and deaths diverging, vaccination, a turning point | "Cases are up but deaths are still falling" |
| `none` | No cause given | "I'd swap this one" |

## C. How strong was the doubt?

| Code | Use when | Invented example |
|---|---|---|
| `clear` | Strong wording, or described as needing change | "We can't send this" |
| `marginal` | Called minor or a judgement call, or another reviewer disagreed | "Could go either way" |
| `unclear` | Neither | "Suggest the median here" |

## Flag: no usable default

The default failed to run or gave zeros. These are reported separately, because
replacing them was not a judgement about a forecast.

## Rules

1. Code only what the words say. Do not infer from the plot, or from what
   happened next.
2. If a message gives a chain of causes, the main code is whatever set the others
   off, not whatever is mentioned first. Bad data that upsets a model is
   `information`, with `rigour` second.
3. Cases and deaths moving in different directions is always `volatility`. If a
   model fault follows from it, `rigour` is second. `information` is kept for
   faulty data.
4. `rigour` needs a named fault, such as an ensemble leaning too heavily on one
   model. Saying only that the default looks wrong is `none`.
5. "Too optimistic" or "too pessimistic" is `level`. `narrow` needs words about
   uncertainty.
6. Words such as "wild" or "mad" count for part A only if the message says what
   was wild. They can still count as `clear` for part C.
7. A near miss is not automatically `marginal`. Strength comes from the wording.
   If reviewers disagreed about whether to change, code `marginal`.

Agreement between coders is measured on part A, the main code in part B, and
part C. Second codes are descriptive only.

## Practice round

Two coders separately coded five statements with the draft codebook. These, and
four others already discussed between the coders, are left out of the agreement
figures.

| Part | Exact matches |
|---|---|
| A. What looked unbelievable | 3 of 5 |
| B. Main reason for doubt | 3 of 5 |
| C. Strength | 5 of 5 |

The differences led to rules 3, 4 and 5, and to the clearer wording of rule 2.
Rule 6 was added at the same time.
