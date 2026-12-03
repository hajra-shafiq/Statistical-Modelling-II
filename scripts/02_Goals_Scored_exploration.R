
# The Question: How do Ashford United's expected goals per match compare at home and away, and does accounting for opponent rank change that comparison.

# Load the match data using a path relative to the RStudio project
matches <- read.csv("data/raw/ashford_matches.csv")

# Count the matches played at each venue by selecting the matches$home_away which is the venue column and then using table() to count how often each label appears.
table(matches$home_away)

# Calculate observed average goals per match at each venue thus 0.87 away and 1.74 at home we are just describing these fixtures.
aggregate(goals_scored ~ home_away, data = matches, FUN = mean)

# Calculate and display the mean goals per match at each venue, tapply() splits the goal counts by venue and applies mean to each group. hence calculating the same average as aggregate() the difference is that this is saved as a named object you can use in the next calculation.
# We can now select the two averages by name ["Home"] and ["Away"]
venue_means <- tapply(matches$goals_scored, matches$home_away, mean)
print(venue_means)


# How many times as many goals did Ashford average at home? thus we can say Ashford scored on average twice as many at home then away.
venue_means["Home"] / venue_means["Away"]


# Now we are fitting the Week 2 GLM factor() tells R that venue is a category. Putting "Away" first makes it the reference category.
# therefore we have just changed how R treats the labels; it doesn't change any fixture or score.
matches$home_away <- factor(
  matches$home_away, levels = c("Away", "Home")
)


# We have now fitted the GLM and saved it as the goals_model which we can reuse this fit to get estimates, intervals and diagnostics.
# goals_scored ~ home_away means we are using goals as the response and venue as the predictor, allowing one expected count for away fixtures and another for home fixtures.
# family = poisson(link = "log") means we are using a Poisson distribution and a log link this allows us to model goal counts, with the regression equation describing the log of the expected count.
# data = matches allows us to find those columns in the matches table and fit the model using the 46 fixtures we have data for.

goals_model <- glm(
  goals_scored ~ home_away,
  family = poisson(link = "log"),
  data = matches
)

# This is Week 2's three-part framework: the distribution is Poisson, the linear predictor is intercept plus a home indicator, and the link is the logarithm. The log is applied to the expected count. with goalless matches still entered into the model as zeros.


# Summary() shows the fitted coefficients, their standard errors and tests. the intercept of -0.1398 is the log of expected away goals and the home coefficient of 0.6931 and is what R adds on the log scale for a home match
summary(goals_model)

# Lets now check the fit of the venue only Poisson model 

# Check the fit of the venue-only Poisson model
plot(
  fitted(goals_model),
  residuals(goals_model, type = "deviance"),
  xlab = "Fitted expected goals",
  ylab = "Deviance residuals"
)
abline(h = 0, col = "red", lty = 2)

# Assess which matches influence the venue-only model
plot(
  cooks.distance(goals_model),
  type = "h",
  xlab = "Match row number",
  ylab = "Cook's distance"
)

# Lecturer's screening threshold: 8/(46 - 2*2) = 0.1905
abline(h = 8 / (46 - 2 * 2), col = "red", lty = 2)









exp(coef(goals_model)["home_awayHome"])
# ["home_awayHome"] picks the home coefficient; exp() takes it back to the scale you want; the exponential poisson coefficient gives a multiplier for expected goals 

# Calculate an approximate 95% confidence interval for the goal ratio; confint.default() takes the home coefficient and its standard error and constructs a 95% Wald interval, on the log scale.
# parm tells R which coefficient you want. exp() converts both endpoints into ratios: 1.17 to 3.42.
# The reference value is. 1 because a ratio of 1 means equal expected counts. The interval excludes 1 under the model assumptions, but it is wide. So "the model estimates twice as many" is a better explanation than "we know Ashford score twice as many at home"

home_log_ci <- confint.default(goals_model, parm = "home_awayHome")
exp(home_log_ci)

# Compare observed goals with fitted goals for the eight-goal match
# fitted() returns the expected goals for each fixture under the fitted model. we save those values beside the observed scores.
# residual(..., type = "deviance") returns a signed measure of disagreement suited to this GLM. A positive value means the observed count is above the fitted count. Squaring it gives that fixture's contribution to residual deviance

matches$fitted_goals <- fitted(goals_model)
matches$deviance_residual <- residuals(goals_model, type = "deviance")


# matches[rows, columns], the part before the comma keeps rows with exactly eight goals. The part the comma selects the four columns you want to inspect.
# Row 8 showed 8 observed versus 1.74 fitted, with residual +3.45, telling us that the venue-only model fitted that observation poorly.
matches[matches$goals_scored == 8,
        c("home_away", "goals_scored", "fitted_goals", "deviance_residual")]


# Sensitivity check: refit without match 8 for comparison only
# update() fits the same formula and model family to that temporary subset, with the original matches and goals_model being unchanged. with -8 referring to the row number, not the score
goals_without_match8 <- update(goals_model, data = matches[-8, ])

# Compare the fitted home-to-away goals ratios
# Each line extracts and exponentiates the corresponding home coefficient. unname() removes Rs original coefficient label so c() can display the two numbers with labels you chose.
# We can see the ratio fell from 2.00 to 1.67. That answers a different question from the residual: the match was unusual and it changed the size of the venue estimate, although the estimate still favored home fixtures.
# This is my Week 1 influence idea carried into a GLM. 
c(
  all_matches = exp(unname(coef(goals_model)["home_awayHome"])),
  without_match8 = exp(unname(coef(goals_without_match8)["home_awayHome"]))
)


# Check dispersion for the main model using all 46 matches (we are checking the Poisson variance assumption)
# first line measures each observed-minus-fitted difference relative to the spread expected under Poisson
# the second squares and sums those differences, then divides by the residual degrees of freedom: 44 for 46 fixture and two estimated coefficients
# The last line displays the ratio, 1.28
# we are using an essential week 2 idea: a distribution specifies variation as well as a mean. Poisson assumes that the variance equals the mean given the predictors.
# A dispersion ratio around 1 is the benchmark. 1.28 suggest some extra variation, but it is a diagnostic clue, not a pass/fail rule.
pearson_residuals <- residuals(goals_model, type = "pearson")
dispersion_ratio <- sum(pearson_residuals^2) / df.residual(goals_model)
dispersion_ratio

# Compare home and away goals while accounting for opponent rank
# We keep the same matches, response, distribution and link. The only change is the formula. + opponent_rank lets expected goals vary with rank, while assuming one common home-to-away ratio at every rank.
goals_rank_model <- glm(
  goals_scored ~ home_away + opponent_rank,
  family = poisson(link = "log"),
  data = matches
)


# summary() give us two comparisons:
# Venue: e^0.69315 = 2.00. comparing home and away at the same opponent rank.
# Rank: e^0.0545 = 1.056. At the same venue, one place lower in the table-- say rank 20 rather than 19 is associated with about 5.6% higher expected goasl. Using rank as a number assumes the same multiplicative change per place throughout the table.

summary(goals_rank_model)

# Compare the home-to-away goal ratios from the two models : this block prints 2.00 unadjusted and 2.00 adjusted. The number stayed the same, but the interpretation changed: the first compares the two venues overall; the second compares them at a given rank.
c(
  unadjusted = exp(unname(coef(goals_model)["home_awayHome"])),
  adjusted_for_rank = exp(unname(coef(goals_rank_model)["home_awayHome"]))
)

# Check whether each opponent rank appears at both venues
with(matches, table(opponent_rank, home_away))
# with(matches,...) lets you refer to the columns without writing matches$ each time. The two-variable table() shows one home and one away fixture at each observed rank. This balance explains why, in this additive Poisson model, including rank leaves the home-to-away ratio unchanged, it doesn't mean rank is irrelevant to goals.



# Repeat the Pearson dispersion check for the adjusted model
rank_pearson <- residuals(goals_rank_model, type = "pearson")
rank_dispersion <- sum(rank_pearson^2) / df.residual(goals_rank_model)
rank_dispersion
# The ratio fell to 0.99, so this check shows no obvious overdispersion after adding rank. it does not test whether fixtures agaisnt the same opponent are independent.



# Test whether opponent rank improves fit after accounting for venue
anova(goals_model, goals_rank_model, test = "Chisq")

# The first model has venue only; the second adds rank. They are nested because setting the rank coefficient to zero recovers the first model. The test asks whether allowing a rank coefficient improves fit after accounting for venue.
# The deviance fell by 8.26 for one extra coefficient (good thing fits the observed matches better), giving approximate p = 0.004. This is the same nested-model reasoning you learned in Week 1 , but here you use a likelihood-ratio test.
# 0.004046 is the p-value. if rank had no association with expected goals after accounting for venue, a drop this large or larger would occur abot out 0.4% of the time, under the model assumptions and the chi-squared approximation.
# Since 0.004 < 0.05, we reject the null hypothesis that the rank coefficient is zero.

# Thus we can conclude that adding opponent rank improved the fit to the observed matches compared with the venue-only model(likelihood-ratio test: 8.26, 1df, p = 0.004)




# I used a Poisson GLM with a log link to model Ashford United’s goals per match. 
# Adding opponent rank to the venue-only model improved fit (likelihood-ratio statistic 8.26, 1 df, \(p=0.004\)). At the same venue, an opponent ranked one place lower was associated with about 5.6% higher expected goals. 
# The fitted home-to-away ratio remained 2.00 because the same opponents were played once at each venue. 
# Pearson dispersion fell from 1.28 to 0.99, so the adjusted model showed no obvious over dispersion by this check. The test assumes independent matches, which may be questionable for fixtures against the same opponent.



# 95% Wald confidence interval for the home-to-away goal ratio,
# adjusting for opponent rank
exp(confint.default(goals_rank_model, parm = "home_awayHome"))

# confint.default() uses the home coefficient and its standard error
# to calculate an approximate 95% Wald interval on the log scale.
# exp() converts both endpoints to the home-to-away goal ratio scale.
#
# At the same opponent rank, Ashford's expected goals per match
# were estimated to be 2.00 times as high at home as away
# (95% Wald confidence interval: 1.17 to 3.42).
#
# A ratio of 1 means equal expected goals at both venues.
# The interval excludes 1, giving evidence of higher expected goals
# at home under the model assumptions. The interval is wide, so
# the size of the home-away difference is uncertain.


# Conclusion
# Including opponent rank improved fit to Ashford's 46 observed
# fixtures compared with the venue-only Poisson model
# (likelihood-ratio statistic = 8.26, 1 df, p = 0.004).
# At the same venue, facing an opponent one place lower in the
# final table was associated with 5.6% higher expected goals.
# At the same opponent rank, expected goals were 2.00 times as
# high at home as away (approximate 95% Wald CI: 1.17 to 3.42).
# The adjusted model showed no obvious overdispersion
# (Pearson ratio = 0.99), but fixtures against the same
# opponent may be related. Prediction on new matches was not tested.




# Examine residuals after accounting for venue and opponent rank
plot(
  fitted(goals_rank_model),
  residuals(goals_rank_model, type = "deviance"),
  xlab = "Fitted expected goals",
  ylab = "Deviance residuals"
)
abline(h = 0, col = "red", lty = 2)



# Influence after accounting for venue and opponent rank
plot(
  cooks.distance(goals_rank_model),
  type = "h",
  xlab = "Match row number",
  ylab = "Cook's distance"
)

# Lecturer's screening rule: n = 46, p = 3
abline(h = 8 / (46 - 2 * 3), col = "red", lty = 2)

# Clearly the match with 8 goals stands out again so we will exclude it and refit the model 

# Sensitivity check only: exclude match 8 from the adjusted model
goals_rank_without8 <- update(
  goals_rank_model,
  data = matches[-8, ]
)

# Compare expected-goal multipliers
exp(cbind(
  all_matches = coef(goals_rank_model),
  without_match8 = coef(goals_rank_without8)
))


# Assess uncertainty after temporarily excluding match 8
exp(confint.default(
  goals_rank_without8,
  parm = c("home_awayHome", "opponent_rank")
))

# Both sensitivity confidence intervals include 1, the value representing no association on the ratio scale 

# Excluding match 8 reduces both estimated associations.
# The home-to-away ratio becomes 1.71 (95% Wald CI: 0.97-2.98).
# The multiplier per opponent-rank place becomes 1.034
# (95% Wald CI: 0.993-1.077).
# Both intervals include 1, showing that the evidence is sensitive
# to this match. This does not establish an absence of association.
# All 46 matches are retained in the main analysis.



# Now we will assess. whether a venue-rank interaction is needed
# The additive model assumes the same home-to-away ratio at every rank. An interaction relaxes that assumption

# Allow the home-away association to vary with opponent rank
goals_interaction_model <- glm(
  goals_scored ~ home_away * opponent_rank,
  family = poisson(link = "log"),
  data = matches
)

# Compare the additive and interaction models using all 46 matches
anova(goals_rank_model, goals_interaction_model, test = "Chisq")

# Adding the venue-rank interaction did not significantly improve fit (FAIL to reject the H0:Binteraction = 0)
# (likelihood-ratio statistic = 0.361, 1 df, p = 0.548).
# We retain the simpler additive model, which assumes a constant
# home-to-away expected-goals ratio across opponent ranks.



# Therefore our conclusion becomes 
# Expected goals were associated with venue and opponent rank. 
# There was insufficient evidence that the home–away ratio varied by opponent rank, so the additive model was retained. 
# However, the estimated associations and strength of evidence were sensitive to the eight-goal match.


# ============================================================
# Goals conceded: associations with venue and opponent rank
# ============================================================

# Compare observed average goals conceded at home and away
aggregate(
  goals_conceded ~ home_away,
  data = matches,
  FUN = mean
)

# Model goals conceded using venue only
conceded_model <- glm(
  goals_conceded ~ home_away,
  family = poisson(link = "log"),
  data = matches
)

summary(conceded_model)

# Home-to-away ratio of expected goals conceded
exp(coef(conceded_model)["home_awayHome"])

# Approximate 95% Wald confidence interval
exp(confint.default(
  conceded_model,
  parm = "home_awayHome"
))

# Expected goals conceded were estimated to be 48% lower at home
# than away (home-to-away ratio = 0.52; 95% Wald CI: 0.27-1.02).
# The interval includes 1, so there is insufficient evidence of
# a venue association at the 5% level using this Wald interval.

plot(
  fitted(conceded_model),
  residuals(conceded_model, type = "deviance"),
  xlab = "Fitted expected goals conceded",
  ylab = "Deviance residuals"
)
abline(h = 0, col = "red", lty = 2)

# Cook's distance for the venue-only goals-conceded model
plot(
  cooks.distance(conceded_model),
  type = "h",
  xlab = "Match row number",
  ylab = "Cook's distance"
)

# Lecturer's screening threshold: n = 46, p = 2
abline(h = 8 / (46 - 2 * 2), col = "red", lty = 2)


# No match exceeds the lecturer's Cook's-distance screening threshold.
# This check does not flag any particularly influential observation
# in the venue-only goals-conceded model.


# Next we will check dispersion

# Assess variation relative to the Poisson variance assumption
conceded_pearson <- residuals(conceded_model, type = "pearson")

conceded_dispersion <-
  sum(conceded_pearson^2) / df.residual(conceded_model)

conceded_dispersion

# Pearson dispersion is 0.68, suggesting less variation than
# assumed by the venue-only Poisson model (underdispersion).

# Account for venue and opponent rank
conceded_rank_model <- glm(
  goals_conceded ~ home_away + opponent_rank,
  family = poisson(link = "log"),
  data = matches
)

summary(conceded_rank_model)

# Does opponent rank improve fit after accounting for venue?
anova(conceded_model, conceded_rank_model, test = "Chisq")

# Adding opponent rank improved fit over the venue-only model
# (likelihood-ratio statistic = 4.914, 1 df, p = 0.0266).
# We retain rank alongside venue, subject to further model checks.
# This does not establish improved prediction on new matches.


# Expected-goal ratios and approximate 95% Wald intervals
exp(coef(conceded_rank_model)[
  c("home_awayHome", "opponent_rank")
])

exp(confint.default(
  conceded_rank_model,
  parm = c("home_awayHome", "opponent_rank")
))

# Check dispersion after accounting for venue and opponent rank
conceded_rank_pearson <- residuals(
  conceded_rank_model,
  type = "pearson"
)

conceded_rank_dispersion <-
  sum(conceded_rank_pearson^2) /
  df.residual(conceded_rank_model)

conceded_rank_dispersion

# Adjusted Pearson dispersion is 0.575, suggesting underdispersion.
# Poisson-based uncertainty estimates should be interpreted with
# this variance mismatch in mind.

plot(
  fitted(conceded_rank_model),
  residuals(conceded_rank_model, type = "deviance"),
  xlab = "Fitted expected goals conceded",
  ylab = "Deviance residuals"
)
abline(h = 0, col = "red", lty = 2)



# Cook's distance after accounting for venue and opponent rank
plot(
  cooks.distance(conceded_rank_model),
  type = "h",
  ylim = c(0, max(0.22, cooks.distance(conceded_rank_model))),
  xlab = "Match row number",
  ylab = "Cook's distance"
)

# Screening threshold: n = 46, p = 3
abline(h = 8 / (46 - 2 * 3), col = "red", lty = 2)



# Allow a venue-rank interaction
conceded_interaction_model <- glm(
  goals_conceded ~ home_away * opponent_rank,
  family = poisson(link = "log"),
  data = matches
)

# Does the interaction improve fit over the additive model?
anova(
  conceded_rank_model,
  conceded_interaction_model,
  test = "Chisq"
)

# Adding the venue-rank interaction did not significantly improve fit
# (likelihood-ratio statistic = 0.133, 1 df, p = 0.716).
# We retain the additive model, which assumes a constant home-to-away
# expected-goals-conceded ratio across opponent ranks.


# Sensitivity check: allow dispersion to differ from 1
conceded_quasi_model <- glm(
  goals_conceded ~ home_away + opponent_rank,
  family = quasipoisson(link = "log"),
  data = matches
)

summary(conceded_quasi_model)

# Quasi-Poisson ratios and approximate 95% t-based intervals
terms <- c("home_awayHome", "opponent_rank")

est <- coef(conceded_quasi_model)[terms]
se <- sqrt(diag(vcov(conceded_quasi_model)))[terms]
critical <- qt(0.975, df = df.residual(conceded_quasi_model))

exp(cbind(
  ratio = est,
  lower_95 = est - critical * se,
  upper_95 = est + critical * se
))

# Allowing for underdispersion leaves the estimated ratios unchanged
# but produces narrower intervals.
# Home-to-away ratio: 0.52 (approximate 95% t-based CI: 0.31-0.88).
# Per-place rank ratio: 0.949 (CI: 0.916-0.985).
# Evidence for the venue association depends on the variance assumption:
# its interval includes 1 under Poisson but excludes 1 under quasi-Poisson.
# These calculations still assume independent matches.


# Fit the interaction model allowing dispersion to differ from 1
conceded_quasi_interaction <- glm(
  goals_conceded ~ home_away * opponent_rank,
  family = quasipoisson(link = "log"),
  data = matches
)

# Compare additive and interaction quasi-Poisson models
anova(
  conceded_quasi_model,
  conceded_quasi_interaction,
  test = "F"
)


# The quasi-Poisson F-test does not support adding the interaction
# (F = 0.229, 1 and 42 df, p = 0.635).
# The additive form remains our preferred simpler model.


# Venue-only model with estimated dispersion
conceded_quasi_venue <- glm(
  goals_conceded ~ home_away,
  family = quasipoisson(link = "log"),
  data = matches
)

# Does adding rank improve fit under quasi-Poisson?
anova(
  conceded_quasi_venue,
  conceded_quasi_model,
  test = "F"
)


# Adding rank improves fit under the quasi-Poisson approach
# (F = 8.547, 1 and 43 df, p = 0.0055).
# Both Poisson and quasi-Poisson comparisons support retaining rank.


# ============================================================
# Combined results: goals scored and goals conceded
# Ratios compare Home with Away, or a one-place increase in rank.
# Each association adjusts for the other predictor.
# ============================================================

ratio_summary <- function(model, outcome, approach, use_t = FALSE) {
  
  terms <- c("home_awayHome", "opponent_rank")
  estimates <- coef(model)[terms]
  standard_errors <- sqrt(diag(vcov(model)))[terms]
  
  critical <- if (use_t) {
    qt(0.975, df = df.residual(model))
  } else {
    qnorm(0.975)
  }
  
  data.frame(
    outcome = outcome,
    approach = approach,
    comparison = c("Home versus Away", "Per additional rank place"),
    ratio = exp(estimates),
    lower_95 = exp(estimates - critical * standard_errors),
    upper_95 = exp(estimates + critical * standard_errors),
    row.names = NULL
  )
}

q2_results <- rbind(
  ratio_summary(
    goals_rank_model, "Goals scored", "Poisson"
  ),
  ratio_summary(
    conceded_rank_model, "Goals conceded", "Poisson"
  ),
  ratio_summary(
    conceded_quasi_model, "Goals conceded",
    "Quasi-Poisson sensitivity", use_t = TRUE
  )
)

# Round only the displayed results
q2_results_display <- q2_results
q2_results_display[c("ratio", "lower_95", "upper_95")] <-
  round(q2_results_display[c("ratio", "lower_95", "upper_95")], 3)

print(q2_results_display, row.names = FALSE)


# ============================================================
# Observed goals and fitted expected counts by rank and venue
# ============================================================

prediction_data <- expand.grid(
  opponent_rank = seq(
    min(matches$opponent_rank),
    max(matches$opponent_rank),
    length.out = 100
  ),
  home_away = levels(matches$home_away)
)

prediction_data$scored <- predict(
  goals_rank_model,
  newdata = prediction_data,
  type = "response"
)

prediction_data$conceded <- predict(
  conceded_rank_model,
  newdata = prediction_data,
  type = "response"
)

old_par <- par(mfrow = c(1, 2), mar = c(4, 4, 3, 1))

for (response in c("goals_scored", "goals_conceded")) {
  
  prediction_column <- if (response == "goals_scored") {
    "scored"
  } else {
    "conceded"
  }
  
  label <- if (response == "goals_scored") {
    "Goals scored"
  } else {
    "Goals conceded"
  }
  
  plot(
    matches$opponent_rank,
    matches[[response]],
    col = ifelse(matches$home_away == "Home", "blue", "darkorange"),
    pch = ifelse(matches$home_away == "Home", 16, 17),
    xlab = "Opponent rank (larger = lower-ranked)",
    ylab = label,
    main = label,
    ylim = range(c(
      0,
      matches[[response]],
      prediction_data[[prediction_column]]
    ))
  )
  
  for (venue in c("Away", "Home")) {
    selected <- prediction_data$home_away == venue
    
    lines(
      prediction_data$opponent_rank[selected],
      prediction_data[[prediction_column]][selected],
      col = if (venue == "Home") "blue" else "darkorange",
      lty = if (venue == "Home") 1 else 2,
      lwd = 2
    )
  }
  
  legend(
    "topleft",
    legend = c("Home", "Away"),
    col = c("blue", "darkorange"),
    pch = c(16, 17),
    lty = c(1, 2),
    bty = "n"
  )
}

par(old_par)

# ============================================================
# Q2 CONCLUSIONS: VENUE, OPPONENT RANK AND GOALS
# ============================================================

# APPROACH
# Separate Poisson GLMs with log links were fitted to goals scored
# and goals conceded across all 46 fixtures. The additive models
# included venue and opponent rank. Rank was treated numerically,
# assuming a constant multiplicative change per additional place.
# The models assume independent fixtures.

# GOALS SCORED
# Ashford averaged 1.74 goals at home and 0.87 away.
# After adjusting for rank, the home-to-away expected-goals ratio
# was 2.00 (approximate 95% Wald CI: 1.17-3.42).
# At the same venue, each one-place increase in opponent rank
# was associated with approximately 5.6% higher expected goals.
#
# Adding rank improved fit over venue alone
# (likelihood-ratio statistic = 8.26, 1 df, p = 0.004).
# Adding a venue-rank interaction did not provide sufficient
# improvement (statistic = 0.361, 1 df, p = 0.548).
# We therefore retained the additive form.
#
# Adjusted Pearson dispersion was approximately 0.99, showing
# no obvious extra-Poisson variation by this check.
# However, the eight-goal match was influential.
# Temporarily excluding it reduced the adjusted home-to-away
# ratio to 1.71 (95% Wald CI: 0.97-2.98) and the per-place rank
# ratio to 1.034 (95% Wald CI: 0.993-1.077).
# Both sensitivity intervals included 1. The estimated directions
# remained the same, but the evidence was sensitive to this match.
# All fixtures were retained in the main analysis.

# GOALS CONCEDED
# Ashford averaged 0.57 goals conceded at home and 1.09 away.
# After adjusting for rank, the home-to-away expected-goals-conceded
# ratio was 0.52, corresponding to an estimated 48% fewer at home.
# Its Poisson 95% Wald CI was 0.27-1.02, including 1.
#
# At the same venue, each one-place increase in opponent rank
# was associated with approximately 5.1% fewer expected goals
# conceded (ratio = 0.949; 95% Wald CI: 0.906-0.995).
# Adding rank improved fit under Poisson
# (likelihood-ratio statistic = 4.914, 1 df, p = 0.0266).
# The interaction was not supported (p = 0.716).
#
# Adjusted Pearson dispersion was 0.575, suggesting underdispersion.
# No fixture exceeded the Cook's-distance screening threshold.
#
# A quasi-Poisson sensitivity analysis allowed dispersion to differ
# from 1. The estimated ratios were unchanged, but intervals narrowed:
# home-to-away ratio = 0.52 (approximate 95% t-based CI: 0.31-0.88);
# per-place rank ratio = 0.949 (CI: 0.916-0.985).
# Rank remained supported (F = 8.547, 1 and 43 df, p = 0.0055).
# The interaction remained unsupported (p = 0.635).
# Evidence for the venue association therefore depends on the
# variance assumption. Quasi-Poisson was not selected simply
# because it produced smaller p-values.

# OVERALL ANSWER AND LIMITATIONS
# The fitted models suggest higher scoring and lower conceding
# at home and against lower-ranked opponents.
# There was insufficient evidence for venue-rank interactions.
# Scoring results were sensitive to the eight-goal match, while
# conceding inference was sensitive to the variance assumption.
#
# These are observational associations, not established causal effects.
# Final opponent rank is a retrospective measure of opposition strength.
# Fixtures against the same opponent may be related, which is not
# accounted for by these models. Dispersion checks do not establish
# independence or adequate fit on their own.
# Predictive performance on new matches was not assessed.
















