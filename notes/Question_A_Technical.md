# Question A — Technical Statistical Analysis

**Model development update:** This document records the original additive logistic regression analysis. Following further investigation of the interaction between age and training load, the proposed revised model uses age bands interacting with training load and retains previous injury count. Additional comparisons, diagnostics and predictions are available in the [revised analysis code](../scripts/Question_A_Revision.R), [supporting outputs](../outputs/question_A_revision/) and [report amendments](Injury_Analysis_Final_Handover.md). The original additive specification remains available for comparison and sensitivity analysis.

Sources: official project/data briefs, Week 1–4 lectures and R code, and Week 11 statistical report-writing guidance. All models, likelihood ratio tests, diagnostics and figures were produced and checked in RStudio using base R and the sandwich package. Model estimates, likelihood ratio comparisons, diagnostic statistics and predicted probabilities were checked against the generated numerical outputs.

## 1. Motivation and validation (task 2)
Which player characteristics are associated with injury during the season? One row per player, 620 players, 24 clubs, 115 injured; no missing values. Age ranges 17–36, BMI 19–27.9, minutes 105–3960, training 1–5, past injuries 0–4. Position is a nominal factor (DEF reference in expanded models). Training load is ordinal and previous injury a count; treating them numerically assumes an equal increment in log odds. Both assumptions are tested below. Team is left to Question C. Minutes are season totals, so can be consequences of injury and are not suitable for a prospective risk model without temporal information.

Observed injury proportions: DEF 15.74% (34/216), FWD 18.38% (25/136), GK 27.42% (17/62), MID 18.93% (39/206). Training 1–5: 15.00%, 11.28%, 15.90%, 25.95%, 25.71%; level 1 has only 20 players. Past injuries 0–4: 10.85%, 19.30%, 27.66%, 38.46%, 42.86%. Observed injury proportions were plotted with Wilson confidence intervals, accounting for differences in sample size between groups. These intervals assume independent players and are descriptive. Joint injury rates and numeric summaries are in the CSV outputs. The joint distribution of training load and previous injuries contains two empty cells and several combinations with very small sample sizes. Consequently, extreme observed injury proportions within these groups provide limited evidence of interaction effects and should be interpreted cautiously. Position differences may reflect differences in the players' other characteristics.

## 2. Model specification (task 6)
Y_i ~ Bernoulli(pi_i); E(Y_i)=pi_i and Var(Y_i)=pi_i(1-pi_i). Conditional independence is a working assumption, examined separately in Question C. logit(pi_i)=eta_i=beta_0 + beta_1 age_i + beta_2 training_load_i + beta_3 prev_injuries_i. Initially consider position, BMI and minutes as additional predictors. The logit maps (0,1) to the real line; inverse logit returns valid probabilities. Odds=pi/(1-pi); for a one-unit change in a numerical predictor, holding other predictors constant, OR=exp(beta). A numerical training score assumes equal log-odds increments, not necessarily equal physiological differences. Maximum likelihood uses the Bernoulli log likelihood sum[y_i eta_i - log(1+exp(eta_i))]. Normal regression neither enforces probability bounds nor models Bernoulli variance.

## 3. Model development
Use nested likelihood ratio tests (LRT): H0 all additional coefficients are zero; H1 at least one differs. Statistic 2(logLik larger - logLik smaller)=deviance smaller - deviance larger; approximate chi-square with difference in parameter counts under regularity and independence. This comparison of low-dimensional nested models is distinct from the invalid saturated-model GOF test for ungrouped binary data. A 5% significance level was used as a reference for exploratory model comparisons. AIC=-2 logLik+2k is a supporting measure, not an automatic decision rule.

Core vs null LR 55.444 (3 df, p=5.52e-12); AIC 547.270 vs 596.714. Full vs core LR 3.046 (5 df, p=.693), AIC 554.224 vs 547.270. Joint removal of position, BMI and minutes is justified by parsimony plus timing concern for minutes. Position separately LR 2.741 (3 df, p=.433); BMI .412 (1 df, p=.521); minutes .298 (1 df, p=.585). These individual addition tests are conditional on the core model, not a sequence of independent confirmatory tests. Core deletion LRTs: age 13.533 (1 df, p=.000234), training 8.591 (1 df, p=.00338), past injuries 31.482 (1 df, p=2.01e-8). Training factor vs numeric LR 4.190 (3 df, p=.242), AIC 549.080; previous injury factor vs numeric .753 (3 df, p=.861), AIC 552.517. Quadratic age .708 (1 df, p=.400); age x prior injury .077 (1 df, p=.781). Both preserve main terms. No compelling evidence for those additions; failure to reject is not proof of exact linearity or absence of effects. Other interactions were not exhaustively searched. No automated p-value fishing. All comparisons in model_comparisons.csv.

## 4. Diagnostics (task 7)
The conventional residual deviance chi-square GOF comparison is unsuitable with one Bernoulli observation per row (Week 4 notes, pages 5–6); the saturated fit has a separate probability per observation and the chi-square approximation is poor. Residual deviance 539.270 on 616 df is not treated as a valid GOF p-value. Use Pearson residuals (y-p)/sqrt(p(1-p)), deviance residuals sign(y-p)*sqrt(-2[y log(p)+(1-y) log(1-p)]), and standardise deviance residuals by sqrt(1-h). The binary outcome yields two residual branches; normality is not assumed. Inspect the diagnostic panel, leverage and Cook's distances. Mean leverage 4/620=.00645; maximum .02970. 54 observations exceed the leverage screening threshold of 2p/n = 0.012903. Using the Cook's distance screening threshold of 8/(n-2p) = 0.013072, 11 observations are flagged. Thresholds are screening rules, not deletion criteria. Two most influential observations (CSV rows 238 and 281, not counting header) have Cook's D .02546; dropping both gives coefficients .1123, .3778, .5343 vs .1053, .3201, .5113. All three associations remain positive after excluding the two most influential observations. The age, training-load and previous-injury coefficients increase by approximately 6.6%, 18.0% and 4.5%, respectively. The direction of the findings is therefore robust to this sensitivity check, although the magnitude of the training-load association exhibits some sensitivity. In the absence of evidence of recording errors, all 620 observations are retained. Convergence achieved; finite estimates and SEs do not suggest obvious separation, but do not guarantee model validity. Calibration across ten groups of fitted probabilities indicates imperfect within-sample agreement between predicted and observed injury proportions. In the lowest-risk group (n=63), the observed injury proportion is 12.70% compared with a mean predicted probability of 5.23%, an underprediction of 7.47 percentage points. In the highest-risk group (n=62), the corresponding proportions are 54.84% and 46.37%, an underprediction of 8.47 percentage points. Intermediate groups exhibit both overprediction and underprediction. These discrepancies limit confidence in individual risk estimates, although sampling variability within groups must also be acknowledged. Brier score .13459 vs null approximately .15108; this is not out-of-sample validation. Grouped calibration is descriptive and tied probabilities are kept together; software may allocate cut-point ties slightly differently. Club-clustered sandwich standard errors calculated in R are 0.03078 for age, 0.12145 for training load and 0.09596 for previous injuries, compared with conventional standard errors of 0.02908, 0.11028 and 0.09112. Accounting for within-club dependence increases estimated uncertainty, particularly for training load, but does not materially alter the substantive conclusions under conventional large-sample inference. With only 24 clubs, treat sandwich inference cautiously; leave random intercept inference to Question C. The ordinary GLM coefficients are not evidence of independent causal effects.

## 5. Interpretation and prediction (task 8)
Final linear predictor: -5.788607 + .105328 age + .320054 training + .511287 previous injuries. Each extra year gives adjusted OR 1.111 (95% Wald CI 1.050–1.176); one step training OR 1.377 (1.110–1.709); one previous injury OR 1.667 (1.395–1.993). Odds changes: +11.1%, +37.7%, +66.7%, respectively. Not probability changes. Two contrasting profiles: age 21, load 1, no prior injury: 3.71% (1.93–7.01%); age 31, load 5, three prior injuries: 64.81% (50.37–76.97%). These are mean-probability intervals computed on the link scale and back transformed, not prediction intervals for an individual binary outcome. The profiles vary all three characteristics, so difference is not attributable to a single variable. No causal claims: omitted confounders, uncertain timing and club dependence remain; one fictional season cannot establish external predictive accuracy.

## 6. Handover and reproducibility
Question C's existing code fits the identical core model before adding club fixed/random effects. Share the core formula, coding and coefficients; avoid duplicating the mixed-model results. Question B is a different unit of observation and needs no merge with player data. Nathan integrates code; Atishaya coordinates group review. Confirm the final allocation, joint deadlines and page budget with group. R file reproduces core models, tests, plots and predictions. The numerical results were reproduced and verified in RStudio. R output formatting, graphics and optional cluster corrections can differ; compare estimates and inferential conventions, not file bytes. See decision and contribution drafts. Do not upload private individual files.


## 7. Supporting statistical evidence

### Data exploration

- [Injury proportions by playing position](../outputs/question_A/injury_by_position.csv)
- [Injury proportions by training load](../outputs/question_A/injury_by_training_load.csv)
- [Injury proportions by previous injuries](../outputs/question_A/injury_by_prev_injuries.csv)
- [Joint injury proportions](../outputs/question_A/joint_injury_rates.csv)
- [Numerical summaries by injury status](../outputs/question_A/numeric_means_by_injury.csv)
- [Predictor correlation matrix](../outputs/question_A/predictor_correlations.csv)
- [Exploratory figure](../outputs/question_A/injury_proportions.png)

### Model development

- [Likelihood ratio comparisons and AIC](../outputs/question_A/model_comparisons.csv)
- [Expanded logistic regression model](../outputs/question_A/full_model.csv)
- [Retained model summary](../outputs/question_A/final_model_summary.txt)

### Diagnostics and sensitivity analysis

- [Diagnostic summary](../outputs/question_A/diagnostic_summary.csv)
- [Observation-level diagnostics](../outputs/question_A/diagnostics.csv)
- [Diagnostic panel](../outputs/question_A/diagnostic_panel.png)
- [Leverage and influence diagnostics](../outputs/question_A/influence_diagnostics.png)
- [Flagged observations](../outputs/question_A/flagged_observations.csv)
- [Calibration results](../outputs/question_A/calibration.csv)
- [Sensitivity to influential observations](../outputs/question_A/sensitivity_drop_top2.csv)
- [Club-clustered standard errors](../outputs/question_A/cluster_SE_optional.csv)

### Statistical interpretation

- [Adjusted odds ratios and confidence intervals](../outputs/question_A/final_odds_ratios.csv)
- [Predicted injury probabilities](../outputs/question_A/example_predictions.csv)

### Reproducibility

- [Complete R script](../scripts/Question_A_Code.R)
- [R session information](../outputs/question_A/session_info.txt)
