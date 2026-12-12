# Question A — Decision notes

| Scheduled date | Decision | Evidence / rationale | Status |
|---|---|---|---|
| 19 Oct 2026 | Use a binomial GLM with a logit link | Comparison with the linear probability model demonstrated the suitability of logistic regression for binary injury data. | Retained |
| 26 Oct 2026 | Investigate multiple player characteristics | Previous injuries showed an association with injury probability. Including other predictors allows adjusted associations to be examined. | Retained |
| 2 Nov 2026 | Assess leverage and influence | Apply the Week 4 thresholds of 2p/n for leverage and 8/(n−2p) for Cook's distance. Flagged observations require investigation rather than automatic removal. | Retained |
| 13 Nov 2026 | Retain age, numerical training load and previous injuries | Additional predictors did not improve fit significantly (p = 0.693). Alternative coding and interaction terms were also considered. The retained model had a lower AIC (547.27 vs 554.22). | Retained |
| 20 Nov 2026 | Assess calibration descriptively | The standard residual-deviance goodness-of-fit test is unsuitable for individual Bernoulli observations. Compare observed and fitted injury proportions within the sample. | Retained |
| 3 Dec 2026 | Retain all 620 observations | Excluding the two most influential observations preserved the direction of all associations, although the training-load coefficient increased by 18%. No recording errors were identified. | Retained |
| 3 Dec 2026 | Assess sensitivity to club-level dependence | Club-clustered standard errors increased uncertainty slightly without materially changing the conclusions under large-sample inference. | Retained |
| 4 Dec 2026 | Report adjusted odds ratios and predicted probabilities | Include 95% Wald confidence intervals and two contrasting player profiles. Avoid causal conclusions and acknowledge the absence of external validation. | Retained |
