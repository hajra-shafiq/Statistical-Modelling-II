Question C – Analysis
Injury rates across clubs
- The dataset covers 620 players from 24 clubs. Out of these, 115 players (18.55%) had an injury.
- The clubs had similar numbers of players (between 24 and 28), so I compared their injury percentages rather than just counting injuries.
- Injury rates were quite different across the clubs. Moorfield FC and Penwick Rangers had the lowest rate at 8.33%, while Grantwick FC had the highest at 44.44%.
Is injury status linked to the club?
- I used a Pearson chi-squared test to check whether injury status was related to club membership.
- The test result was \(\chi^2 = 25.806\), with 23 degrees of freedom and a p-value of 0.3101.
- Some of the expected counts were quite small: 31.25% were below five. Because of this, I also ran a Monte Carlo test using 10,000 simulations. It gave a p-value of 0.3055.
- Both p-values are above 0.05, so there isn't enough evidence to say that injury rates are linked to club membership.
- Grantwick FC stood out. It contributed 11.98 to the chi-squared statistic and had a standardised residual of 3.54 for injured players. In other words, it had more injured players than the test would expect if club and injury status were unrelated. However, the overall test was not significant, so this result needs to be treated with care.
Player characteristics
- I compared the players' ages, training loads and previous injury records.
- Players who had been injured were older on average (26.27 years) than those who had not (24.79 years).
- They also had a higher average training load (3.49 compared with 3.14) and more previous injuries (1.44 compared with 0.78).
- When I compared the clubs, training load had the strongest relationship with injury rate (\(r = 0.47\)). The relationships with average age and previous injuries were weaker (both \(r = 0.23\)).
- Grantwick FC had both the highest injury rate and above-average figures for age (26.15 years) and training load (3.56). These factors might help explain its higher rate, although the club-level comparisons alone cannot show why individual players get injured.
Logistic regression
- I fitted a baseline logistic regression model using age, training load and previous injuries to explain injury status.
- All three variables had positive, statistically significant results in the baseline model:
  - Age: coefficient = 0.105 (p = 0.000292).
  - Training load: coefficient = 0.320 (p = 0.003705).
  - Previous injuries: coefficient = 0.511 (p = 2.01 × 10⁻⁸).
- This means that higher age, training load and number of previous injuries were each linked to higher odds of injury, when the other variables were held constant.
- I then fitted a fixed-effects model to see whether adding club membership made the model better.
- The comparison gave a likelihood ratio statistic of 20.833, with 23 degrees of freedom and a p-value of 0.5882. This is not significant, so adding the club terms did not improve the model in a meaningful way.
- I also fitted a random-intercept model to allow for differences between clubs. The estimated club-level variance was zero, and the model produced a singular fit.
- The likelihood ratio statistic for the random effect was effectively zero (p = 1), so the model did not find evidence of extra variation between clubs after taking the player characteristics into account.
- The AIC and BIC also favoured the baseline model. Overall, the simpler model was the better choice, and the estimates for the three player characteristics stayed fairly similar across the models.
Model checks
- The estimated standard deviation for the club random effect was zero. Its 95% confidence interval was 0 to 0.456, though, so some club-level variation cannot be ruled out completely.
- All estimated club random effects were zero. This meant the Q–Q plot could not tell me much about whether the random effects followed a normal distribution.
- Cook's distance flagged 51 observations above the usual reference line of \(4/n\). The largest Cook's distance was 0.0255.
- I removed the two most influential observations (238 and 281) and refitted the model. The coefficients changed only slightly, and all three remained positive. This suggests that the main results were not being driven by those two players.
- I also checked whether the relationship between the predictors and injury risk needed a more flexible form. The comparison with the baseline model gave \(\chi^2 = 5.607\), with 5 degrees of freedom and a p-value of 0.3464. There was no clear reason to use the more complicated model.
- Finally, I checked how closely the predicted injury risks matched the actual injury rates. The observed injury rate generally increased across the groups with higher predicted risk, although the predictions were not exact.
- In the highest-risk group, 54.84% of players had an injury, compared with an average predicted probability of 46.37%.
Main findings
- The baseline logistic regression was the best model to keep because it was simpler and adding club membership did not significantly improve the fit.
- Age, training load and previous injuries were all linked to higher injury odds in the baseline model.
- Based on these results, injury prevention could focus on players' training loads and injury histories, as well as age, rather than singling out clubs just because their injury percentages are high.
- This does not prove that clubs have no effect. There were only 24 clubs in the dataset, and the confidence interval for the random-effect standard deviation leaves room for some club differences.
- Looking at more clubs and including extra information about their training and support arrangements would help explore this further.
