# adopexa

The **updated ADO index (2012)** for **all-cause death within 3 years** in people with COPD (GOLD stages I–IV, aged 40 or older), packaged as a ModelsCloud service. It returns two things, labelled separately:
- the **individual probability** from the published logistic equation, and
- the **0–14 point score** with the published 3-year mortality for that score.

This is not the original 2009 ADO index (0–10 points), the updated BODE index, or a later recalibration.

**Source**
- Puhan MA, Hansel NN, Sobradillo P, et al. Large-scale international validation of the ADO index in subjects with COPD: an individual subject data analysis of 10 cohorts. *BMJ Open* 2012;2:e002152. [doi:10.1136/bmjopen-2012-002152](https://doi.org/10.1136/bmjopen-2012-002152). Open access under CC BY-NC 2.0 ([PMC3533065](https://pmc.ncbi.nlm.nih.gov/articles/PMC3533065/)).

## Model

Logistic regression of 3-year death, refitted in 10 221 people (Methods; Table 2):

```
logit(p) = −5.640 − 0.0288 × FEV1 (% predicted) + 0.2585 × mMRC (0–4) + 0.0703 × age (years)
```

The coefficients are per unit and uncentred. At the reference midpoints (FEV1 87%, mMRC 0, age 44.5) the equation gives 0.66%, against 0.7% in Table 4 for score 0. At the top midpoints (25%, 4, 84.5) it gives 64.9%, against 64.5% for score 14.

## Point score (Table 2)

| FEV1 % predicted | Points | mMRC | Points | Age | Points |
|---|---|---|---|---|---|
| ≥ 81 | 0 | 0 | 0 | 40–49 | 0 |
| 65–80 | 1 | 1–2 | 1 | 50–59 | 2 |
| 50–64 | 2 | 3 | 2 | 60–69 | 4 |
| 36–49 | 3 | 4 | 3 | 70–79 | 5 |
| ≤ 35 | 4 | | | ≥ 80 | 7 |

- **FEV1 = 50%.** Table 3 prints the bands as 51–64 and 36–50, which gives 3 points at 50; Table 2 gives 2. Table 2 is used, because its band midpoints (57.0 and 42.5) are the ones the points were derived from. A note is returned for FEV1 from 50 to under 51.
- **Non-integer values** use each band's lower bound (FEV1 35.5 → 4 points; age 49.9 → 0).
- **Score-to-risk** is Table 4: 3-year mortality from 0.7% (score 0) to 64.5% (score 14), with 95% CIs, rounded to 0.1. For one patient it can differ from the equation, which uses exact values rather than bands. For example, age 60, mMRC 3, FEV1 50%: score 8 (14.5%), equation 11.0%.

## Inputs

- `age`, years, 40 or older (the cohorts and the point table start at 40).
- `mmrc`, the modified MRC dyspnoea scale, a whole number from 0 to 4 (not the original 1–5 MRC scale).
- `fev1_pct`, FEV1 as % of predicted, post-bronchodilator where available; for example 55, not 0.55 or litres.

## Validation

| Check | Result |
|---|---|
| Table 2 column β × (W − W_reference), all 12 non-reference categories | reproduced to the printed 3 decimals |
| Table 2 points from "1 point per 0.40", rounded | all 12 reproduced |
| Table 4 score-to-risk, scores 0 and 14 at the category midpoints | 0.7% and 64.5% (95% CI 61.2–67.7) |
| 15 cases computed independently (Python), including every band boundary | linear predictor and probability to 1e-12; score and Table 4 risk identical |
| Independent calculator for the 2012 equation | none found. Public ADO calculators use the 2009 index. |

## Service

```r
model_run(age = 61, mmrc = 1, fev1_pct = 66)
# 3-year risk 4.77% (equation); ADO score 6, Table 4 risk 7.2%
```

The coefficients and tables are published facts reused with citation. The article is CC BY-NC 2.0, so this service is for non-commercial use, with citation of the 2012 paper. It is not endorsed by the authors.
