# Handover for group review

## Updated Question A and Question C baseline

Question A's proposed revised formula is `injured ~ age_band * training_load + prev_injuries`, binomial(logit), with age bands 17–23, 24–27 and 28+. All 620 player observations are retained.

The age-by-training-load interaction improves model fit (p < 0.001). The banded model provides interpretable age-specific training-load associations and favourable grouped calibration (Hosmer–Lemeshow p = 0.505). The continuous-age interaction has lower AIC (535.30 versus 539.68), so the choice of age bands reflects the importance of interpretation alongside model fit.

Following the final review, sensitivity to all 13 observations flagged by Cook's distance was assessed. Removing these observations temporarily preserved the directions of the principal associations, although their magnitudes changed. All 620 observations remain in the final model

The estimated odds ratio for each additional previous injury is 1.68 (95% CI 1.40–2.02). Training-load odds ratios are 0.66, 1.44 and 2.21 for ages 17–23, 24–27 and 28+, respectively.

The Question C baseline has been checked using the revised player model. Adding club as a fixed factor does not significantly improve fit (LR = 20.51, p = 0.611). The random-intercept model estimates a club standard deviation of zero. Ashford recorded four injuries compared with 4.14 expected.

The original additive model is retained as preliminary analysis and as a sensitivity comparison. Question B remains independent of the player-level analyses.

## Revised analysis files

- [Analysis 1 R code](../scripts/Analysis1_injuries.R)
- [Shared injury model](../scripts/Shared_Injury_Model.R)
- [Additional model comparisons and diagnostics](../scripts/Question_A_Revision.R)
- [Question C baseline checks](../scripts/Question_C_Baseline_Check.R)
- [Question A revised outputs](../outputs/question_A_revision/)
- [Question C supplementary outputs](../outputs/question_C_reconciliation/)
- [Report amendments](Injury_Analysis_Final_Handover.md)

## Original additive model development

The original Question A candidate core formula was `injured ~ age + training_load + prev_injuries`, binomial(logit), without a club factor. All three predictors were numerical, with 620 observations and no missing values. Coefficients were: intercept -5.788607; age 0.105328; training load 0.320054; previous injuries 0.511287. This specification was also used as the original Question C baseline and remains available as a preliminary analysis and sensitivity comparison. The revised age-band interaction model now provides the proposed common baseline for the final player-adjusted club analysis. Question B is match-level and remains independent of the player analysis.

## Question A files

- [Technical statistical analysis](Question_A_Technical.md)
- [Group report section](Question_A_Report_Draft.md)
- [Statistical decisions](decision-notes_Hussain_PROPOSED.md)
- [Reproducible R code](../scripts/Question_A_Code.R)
- [Statistical outputs](../outputs/question_A/)


## Supplementary predictive validation

Leave-one-club-out cross-validation was retained as a
supplementary model assessment. The continuous interaction
achieved lower AIC, Brier score and log-loss than the
age-band interaction.

Nevertheless, the banded specification was retained
because the primary objective is to interpret age-specific
injury associations rather than optimise prediction.
This acknowledges the trade-off between predictive
performance and practical interpretability.

Cross-validation is an internal comparison of fixed
candidate specifications, not independent validation
of the complete model-selection process.

[Supporting model comparisons](../outputs/question_A_revision/candidate_models.csv)
