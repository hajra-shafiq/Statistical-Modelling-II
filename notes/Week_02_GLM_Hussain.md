# Week 2 — Introduction to generalised linear models

**RStudio execution and numerical verification:**  19 October 2026. 

## Objective and data
The two shared datasets contain 620 players from 24 clubs and 46 Ashford matches. No missing values were found.

## Mathematical foundation (Week 2)
A GLM has a random component (response distribution from the exponential family), a systematic component (linear predictor eta = X beta), and a link g(mu)=eta. For independent Bernoulli observations with probability pi, f(y)=pi^y (1-pi)^(1-y), E(Y)=pi and Var(Y)=pi(1-pi). Writing theta=log(pi/(1-pi)) gives f(y)=exp(y theta-log(1+exp(theta))). The canonical link is therefore logit; its inverse is pi=exp(eta)/(1+exp(eta)). For the Poisson, E(Y)=Var(Y)=lambda, the canonical link is log(lambda); for a normal response the identity link is canonical. R uses iterative reweighted least squares to estimate GLM coefficients; it maximises the corresponding likelihood. The binary log-likelihood is sum[y eta-log(1+exp(eta))]. These are the core concepts from the Week 2 notes and Bernoulli derivation.

## Exploration
There were 115 injuries (18.55%). Observed injury proportions by previous-injury count 0–4 were 10.85%, 19.30%, 27.66%, 38.46%, and 42.86%. Fit an introductory one-predictor model with previous injuries, and compare it to a linear probability model. The logistic model gives fitted probabilities 11.66%, 17.92%, 26.53%, 37.39%, and 49.69%. The linear model gives 10.84%, 19.37%, 27.91%, 36.44%, and 44.97%. The supporting numerical results and figures are linked in the reproduction section below. The linear model does not give impossible predictions in this observed range; nevertheless it cannot enforce probability bounds in general, and binary responses have nonconstant conditional variance. The logit model respects both the support and the mean–variance relationship. The final logistic model must consider other predictors; these are unadjusted associations only.

### Preliminary model comparison

The intercept-only logistic model has a null deviance of 594.71, while including previous injuries reduces the deviance to 562.71.

A likelihood ratio test compares the null hypothesis that the previous-injuries coefficient is zero against the alternative that it is non-zero. The reduction in deviance is 32.00 on one degree of freedom (p = 1.542 × 10⁻⁸), providing strong evidence of an unadjusted association between previous injuries and injury during the season, subject to the model assumptions.

The estimated coefficient of 0.50308 corresponds to an odds ratio of approximately 1.654. Each additional previous injury is therefore associated with approximately 65.4% higher estimated injury odds.

This should not be interpreted as a 65.4 percentage-point increase in injury probability or as a causal relationship.

The observed injury proportions depend on different sample sizes. In particular, the estimate for players with four previous injuries is based on only 21 players and should therefore be interpreted with greater caution.

Potential confounding by age, training load and other player characteristics will be investigated in Question A. Dependence between players within clubs is a further limitation to be considered in Question C.



For the count response, a Poisson GLM with a log link is an appropriate initial candidate. The observed mean and variance of goals scored are 1.304 and 1.994 respectively. The variance is approximately 1.53 times the mean, suggesting that the equidispersion assumption of the intercept-only Poisson model requires further investigation. However, the raw mean–variance comparison alone does not establish conditional overdispersion, since differences in venue and opponent strength may explain some of the variability. Detailed conditional Poisson modelling is reserved for Question B. For a continuous outcome such as BMI, a normal model with an identity link is an appropriate starting point, subject to diagnostic checks.

## Next steps
Fit an additive injury GLM in Question A; test whether coding training load as numerical is reasonable; assess residuals, influence and the possible dependence within clubs.  

## Reproduction

The investigation can be reproduced by running
`scripts/Week_02_GLM_Hussain.R` from the shared RStudio project root.

The calculations were reproduced in RStudio using R version 4.6.2. The regression coefficients, likelihood ratio statistic and fitted probabilities were numerically verified.

All supporting tables and figures are generated directly from the original datasets.

### Supporting files

- [Complete R script](../scripts/Week_02_GLM_Hussain.R)
- [Fitted probabilities](../outputs/week02/fitted_probabilities.csv)
- [GLM comparison figure](../outputs/week02/glm_comparison.png)
- [Injury proportions and sample sizes](../outputs/week02/injury_summary.csv)
- [R session information](../outputs/week02/session_info.txt)