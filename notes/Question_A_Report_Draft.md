# Question A — Player characteristics and injury

**Model development update:** This draft describes the initial additive model. The proposed revised Analysis 1 incorporates an interaction between age band and training load. The updated statistical interpretations, odds ratios, predicted probabilities and report figure are provided in the [report amendments](Injury_Analysis_Final_Handover.md).


Of 620 players across 24 clubs, 115 (18.5%) experienced an injury. Injury proportions increased from 10.8% among players with no previous injuries to 42.9% among those with four. The observed rate was also higher at training loads 4–5 than at loads 2–3. These comparisons motivate adjusting for multiple player characteristics rather than attributing crude differences to individual variables.

A Bernoulli GLM with a logit link was fitted, as injury is binary and its probability must remain between zero and one. The additive model containing age, training load and previous injuries was retained: adding position, BMI and minutes played jointly did not improve fit materially (likelihood ratio χ²(5)=3.05, p=0.693). Likelihood ratio tests supported retaining age (χ²(1)=13.53, p<0.001), training load (χ²(1)=8.59, p=0.003) and previous injuries (χ²(1)=31.48, p<0.001). Treating either discrete predictor as a factor, allowing quadratic age or including an age-by-previous-injury interaction did not give compelling evidence of improvement (all p≥0.24). The simpler numerical coding was retained. The usual residual-deviance goodness-of-fit test is inappropriate for ungrouped binary data. Influence diagnostics flagged 11 observations using Cook's distance. Excluding the two most influential players preserved the direction of all three associations, although the training-load coefficient increased by 18%. All valid observations were retained. Within-sample calibration was imperfect, particularly in the highest-risk group, where the observed injury proportion was 54.8% compared with a predicted 46.4%.

| Predictor (one-unit increase) | Adjusted odds ratio (95% CI) |
|---|---:|
| Age (year) | 1.11 (1.05–1.18) |
| Training load (step) | 1.38 (1.11–1.71) |
| Previous injury | 1.67 (1.39–1.99) |

*Table A1. Adjusted odds ratios and 95% Wald confidence intervals from the retained logistic regression.*

Holding the other predictors constant, each additional year of age, training-load level and previous injury was associated with approximately 11%, 38% and 67% higher injury odds, respectively. Estimated injury probabilities were 3.7% (95% CI 1.9–7.0%) for a 21-year-old at load 1 with no previous injuries, and 64.8% (50.4–77.0%) for a 31-year-old at load 5 with three prior injuries. These associations do not establish causality: injury may itself affect playing time, and dependence between players within clubs is considered separately in Question C. Predictive performance in new seasons has not been established.

**Executive summary candidate:** Older players, those with higher training loads and those with more previous injuries had higher adjusted injury odds; previous injury history was a particularly strong association.

**Conclusion candidate:** Player characteristics explain some variation in observed injury risk, but uncertainty, club-level dependence and observational timing limit causal and prospective interpretation.
