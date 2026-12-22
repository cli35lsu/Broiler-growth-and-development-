# Broiler growth, muscle and breast quality in R

**All data is simulated. These are not results from real chickens.** The effects were chosen in `make_data.R` to give the analysis something to find.

The simulated study has 240 birds in 20 pens. Ten pens get full feed. Ten get limited feed from day 7 to day 21. Birds are weighed every week, and muscles, leg bones and organs are weighed at day 42.

## Run it

You need R with `nlme`, `lme4`, `ggplot2`, `dplyr`, `patchwork` and `scales`. From this folder:

```
Rscript make_data.R
Rscript analysis.R
Rscript figures.R
```

`figures.R` needs macOS, and saves to an `images` folder two levels up.

## Figures

| Image | Shows |
|---|---|
| 17-body-weight-gain | Body weight and daily gain by week |
| 17b-muscle-weight | Breast and thigh weight |
| 17c-muscle-to-body | Muscle as a percentage of body weight |
| 17d-bone-ratio | Tibia and femur as a percentage of body weight, and muscle per gram of bone |
| 17e-organ-to-muscle | Heart, liver and gizzard per 100 g of breast muscle |
| 17f-white-striping-woody-breast | How often the two breast conditions occur together, with the odds ratio |
| 17g-odds-ratios | Odds ratios for each condition by feed, sex, breast weight, body weight and breast share |

## Method

- **The pen is the unit of treatment.** Whole pens got a feeding program, so the models include a random effect for pen. Treating the 240 birds as independent would overstate the evidence.
- **Weights and ratios:** linear mixed models with feeding program and sex. Ratios are worked out for each bird first.
- **White striping and woody breast:** logistic mixed models, for moderate or severe cases against none or mild.
- **Odds ratios are not risk ratios.** An odds ratio of 3.6 doesn't mean 3.6 times as likely. Here, 38% of birds with white striping had woody breast, against 15% without.
- `results/day42_comparison.csv` also has p-values adjusted for testing 11 measures (Holm).
