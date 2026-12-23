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
| 22 Dec 2026 | Include an interaction between age and training load | The continuous-age interaction improved fit relative to the additive model (LR = 13.97, p < 0.001). The age-band interaction also improved fit relative to the age-band additive model (LR = 16.69, p < 0.001). | Retained |
| 22 Dec 2026 | Use three age bands in the player injury model | The banded model provides interpretable age-specific training-load associations and favourable grouped calibration (p = 0.505). The continuous interaction has lower AIC and slightly better cross-validated predictive performance. | Retained |
| 22 Dec 2026 | Retain numerical training load and previous injury count | Additional tests under the interaction model did not provide sufficient evidence for more flexible coding, further interactions or the inclusion of position, BMI and minutes played. | Retained |
| 22 Dec 2026 | Retain all 620 player observations | Cook's distance flagged 13 observations. Temporarily excluding the two most influential observations preserved the direction of the principal associations. | Checked |
| 22 Dec 2026 | Report age-specific training-load odds ratios | The estimated odds ratios per additional training-load level are 0.66, 1.44 and 2.21 for ages 17–23, 24–27 and 28+, respectively. | Checked |
| 22 Dec 2026 | Use the revised player model as the Question C baseline | Adding club as a fixed factor gives LR = 20.51 (23 df), p = 0.611. The random-intercept model estimates zero additional club variance. Alternative player models support the same qualitative conclusion. | Retained |
| 22 Dec 2026 | Update the predicted injury probabilities and report figure | Use player profiles represented in the observed data, Wilson confidence intervals for observed proportions and grouped calibration to summarise model fit. | Checked |
