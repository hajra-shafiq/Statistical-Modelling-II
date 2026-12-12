############################
# 0. IMPORT AND PREPARE DATA
############################

# Open a file-selection window so you can choose the match data file.
matches <- read.csv("data/raw/ashford_matches.csv")

# Check that the file imported correctly.
names(matches)
head(matches)
str(matches)
summary(matches)

# Tell R that home_away represents categories rather than ordinary text.
matches$home_away <- factor(
  matches$home_away,
  levels = c("Home", "Away")
)

# Create a centred version of opponent rank by subtracting the average rank.
matches$rank_c <- matches$opponent_rank -
  # Calculate the average opponent rank across all matches.
  mean(matches$opponent_rank)

# Check how many matches are recorded in each home/away category.
table(matches$home_away)


###############################################
# 1. QUESTION 1: MODELLING GOALS SCORED
###############################################

############################
# 1(a). EXPLORE GOALS SCORED
############################

# Calculate Ashford's average number of goals scored at home and away.
aggregate(
  goals_scored ~ home_away,
  data = matches,
  FUN = mean
)

# Calculate how much goals scored vary between matches at home and away.
aggregate(
  goals_scored ~ home_away,
  data = matches,
  FUN = var
)

# Calculate the mean and variance together for each home/away category.
aggregate(
  goals_scored ~ home_away,
  data = matches,
  FUN = function(x) c(
    # Calculate the average number of goals in the group.
    mean = mean(x),
    # Calculate how spread out the goals are in the group.
    variance = var(x)
  )
)

# Plot goals scored against the opponent's final league rank.
plot(matches$opponent_rank, matches$goals_scored,
  xlab = "Opponent Rank",
  ylab = "Goals Scored",
  main = "Goals Scored Against Opponent Rank",
  pch = 19,
  col = ifelse(matches$home_away == "Home", "blue", "red")
)

# Add a key to the graph explaining what the two colours represent.
legend(
  "topleft",
  legend = c("Home", "Away"),
  col = c("blue", "red"),
  pch = 19
)

# Calculate the Pearson correlation between opponent rank and goals scored.
cor(matches$opponent_rank, matches$goals_scored)


#########################################
# 1(b). FIT THE FULL POISSON MODEL
#########################################

### Fit a Poisson regression model including home/away, opponent rank and an interaction allowing the rank relationship to differ by venue.
model_full <- glm(
  goals_scored ~ home_away * rank_c,
  family = poisson(link = "log"),
  data = matches
)

# Display the estimated coefficients and statistical results for the full model.
summary(model_full)


#########################################
# 1(c). SELECT THE GOALS-SCORED MODEL
#########################################

# Fit a model with home/away and opponent rank, but no interaction.
model_additive <- glm(
  goals_scored ~ home_away + rank_c,
  family = poisson(link = "log"),
  data = matches
)

# Compare the additive model with the full model to test whether the interaction helps.
anova(
  model_additive,
  model_full,
  test = "Chisq"
)

# Fit a model that uses only home/away status to explain goals scored.
model_home <- glm(
  goals_scored ~ home_away,
  family = poisson(link = "log"),
  data = matches
)

# Test whether adding opponent rank improves the home/away-only model.
anova(
  model_home,
  model_additive,
  test = "Chisq"
)

# Fit a model that uses only opponent rank to explain goals scored.
model_rank <- glm(
  goals_scored ~ rank_c,
  family = poisson(link = "log"),
  data = matches
)

# Test whether adding home/away status improves the rank-only model.
anova(
  model_rank,
  model_additive,
  test = "Chisq"
)

# Display the coefficient estimates from the selected additive model.
coef(model_additive)


############################################################
# 1(d). CHECK MODEL FIT, DISPERSION AND INFLUENTIAL MATCHES
############################################################

# Display the full statistical summary of the selected goals-scored model.
summary(model_additive)

### Divide the model's residual deviance by its residual degrees of freedom.
# Gives a quick check of whether the model's remaining variation is unusual.
deviance(model_additive) /
  df.residual(model_additive)

# Add together the squared Pearson residuals from the selected model.
pearson <- sum(
  residuals(model_additive, type = "pearson")^2
)

# Divide the Pearson residual total by the residual degrees of freedom.
dispersion <- pearson /
  df.residual(model_additive)

# Print the Pearson dispersion estimate.
dispersion

# Display the match or matches in which Ashford scored exactly eight goals.
subset(
  matches,
  goals_scored == 8
)

# Calculate Cook's Distance for every match to assess how influential it is.
cooks <- cooks.distance(model_additive)

# Show the five largest Cook's Distance values, starting with the largest.
sort(cooks, decreasing = TRUE)[1:5]

# Plot the Cook's Distance values so unusually influential matches are easier to spot.
plot(
  cooks,
  type = "h",
  main = "Cook's Distance",
  ylab = "Cook's Distance"
)

# Add a horizontal reference line for the rough 4 divided by sample size guideline.
abline(
  h = 4 / nrow(matches),
  col = "red",
  lty = 2
)

# Standardised residuals: identify matches with unusually large errors.
rstandard(model_additive)

# Leverage values: which matches have unusual explanatory-variable values.
hatvalues(model_additive)

# Create a second dataset that excludes the specific 8-0 home match against rank 24.
# The original centred rank variable is kept unchanged for a fair comparison.
matches_no_outlier <- subset(
  matches,
  !(home_away == "Home" &
      goals_scored == 8 &
      opponent_rank == 24)
)

# Refit the additive Poisson model using the dataset without the 8-0 match.
model_no_outlier <- glm(
  goals_scored ~ home_away + rank_c,
  family = poisson(link = "log"),
  data = matches_no_outlier
)

# Display the results of the model fitted without the 8-0 match.
summary(model_no_outlier)

# Display the original model's coefficients for comparison.
coef(model_additive)

# Display the coefficients after removing the 8-0 match.
coef(model_no_outlier)

# Calculate and display the Pearson dispersion for both versions of the model.
c(
  original = sum(
    residuals(model_additive, type = "pearson")^2
  ) / df.residual(model_additive),
  # Calculate dispersion using the dataset without the 8-0 match.
  without_outlier = sum(
    residuals(model_no_outlier, type = "pearson")^2
  ) / df.residual(model_no_outlier)
)

# Fit a quasi-Poisson version of the original additive goals-scored model.
# Allows the variance to be a multiple of the mean rather than forcing equality.
model_quasi <- glm(
  goals_scored ~ home_away + rank_c,
  family = quasipoisson(link = "log"),
  data = matches
)

# Display the quasi-Poisson coefficient estimates and adjusted standard errors.
summary(model_quasi)


############################################################
# 2. QUESTION 2: MODELLING GOALS CONCEDED
############################################################

############################
# 2(a). EXPLORE GOALS CONCEDED
############################

# Calculate the average number of goals Ashford concedes at home and away.
aggregate(
  goals_conceded ~ home_away,
  data = matches,
  FUN = mean
)

# Calculate how much goals conceded vary between home and away matches.
aggregate(
  goals_conceded ~ home_away,
  data = matches,
  FUN = var
)

# Plot goals conceded against the opponent's final league rank.
plot(
  matches$opponent_rank,
  matches$goals_conceded,
  xlab = "Opponent Rank",
  ylab = "Goals Conceded",
  main = "Goals Conceded Against Opponent Rank",
  pch = 19,
  col = ifelse(matches$home_away == "Home", "blue", "red")
)

# Add a key explaining which colour represents each match category.
legend(
  "topleft",
  legend = c("Home", "Away"),
  col = c("blue", "red"),
  pch = 19
)


#########################################
# 2(b). FIT THE GOALS-CONCEDED MODELS
#########################################

# Fit the full Poisson model for goals conceded, including the interaction.
model_conceded_full <- glm(
  goals_conceded ~ home_away * rank_c,
  family = poisson(link = "log"),
  data = matches
)

# Fit the additive Poisson model for goals conceded, without the interaction.
model_conceded_add <- glm(
  goals_conceded ~ home_away + rank_c,
  family = poisson(link = "log"),
  data = matches
)


#########################################
# 2(c). SELECT THE GOALS-CONCEDED MODEL
#########################################

# Test whether the interaction improves the additive goals-conceded model.
anova(
  model_conceded_add,
  model_conceded_full,
  test = "Chisq"
)

# Fit a goals-conceded model that includes only home/away status.
model_conceded_home <- glm(
  goals_conceded ~ home_away,
  family = poisson(link = "log"),
  data = matches
)

# Test whether adding opponent rank improves the home/away-only model.
anova(
  model_conceded_home,
  model_conceded_add,
  test = "Chisq"
)

# Fit a goals-conceded model that includes only opponent rank.
model_conceded_rank <- glm(
  goals_conceded ~ rank_c,
  family = poisson(link = "log"),
  data = matches
)

# Test whether adding home/away status improves the rank-only model.
anova(
  model_conceded_rank,
  model_conceded_add,
  test = "Chisq"
)

# Display the coefficient estimates from the selected goals-conceded model.
coef(model_conceded_add)


#########################################
# 2(d). CHECK UNDERDISPERSION
#########################################

# Add together the squared Pearson residuals from the goals-conceded model.
pearson_conceded <- sum(
  residuals(model_conceded_add, type = "pearson")^2
)

# Divide the Pearson residual total by the model's residual degrees of freedom.
dispersion_conceded <- pearson_conceded /
  df.residual(model_conceded_add)

# Print the estimated dispersion for the goals-conceded model.
dispersion_conceded

### Fit a quasi-Poisson version of the additive goals-conceded model.
# This allows the variance to be scaled by an estimated dispersion value.
model_conceded_quasi <- glm(
  goals_conceded ~ home_away + rank_c,
  family = quasipoisson(link = "log"),
  data = matches
)

# Display the quasi-Poisson results, including standard errors adjusted for dispersion.
summary(model_conceded_quasi)


############################################################
# 3. QUESTION 3: INTERPRET THE MODELS FOR THE MANAGER
############################################################

#########################################
# 3(a). RATE RATIOS
#########################################

# Exponentiate every coefficient in the goals-scored model to express it as a rate ratio.
exp(coef(model_additive))

# Extract the estimated coefficients from the goals-scored additive model.
b <- coef(model_additive)

# Calculate the home-to-away rate ratio.
home_RR <- exp(-b["home_awayAway"])

# Display how the expected goals scored at home compare with away, holding rank constant.
home_RR

# Extract the estimated coefficients from the goals-conceded additive model.
b_conceded <- coef(model_conceded_add)

# Calculate the home-to-away rate ratio for goals conceded.
home_RR_conceded <- exp(
  # Reverse the away-versus-home coefficient to obtain home compared with away.
  -b_conceded["home_awayAway"]
)

# Display how expected goals conceded at home compare with away.
home_RR_conceded

# Calculate the rate ratio for facing an opponent whose league rank is ten places higher.
rank_RR <- exp(
  10 * coef(model_additive)["rank_c"]
)

# Display the rate ratio for scoring against an opponent ten places lower in the table.
rank_RR

# Calculate the ten-place opponent-rank rate ratio for goals conceded.
rank_RR_conceded <- exp(
  10 * coef(model_conceded_add)["rank_c"]
)

# Display the rate ratio for goals conceded against an opponent ten places lower.
rank_RR_conceded


#########################################
# 3(a). 95% CONFIDENCE INTERVALS
#########################################

# Calculate rate ratios and 95% confidence intervals for all goals-scored coefficients.
exp(cbind(
  RR = coef(model_additive),
  # Add the lower and upper confidence limits for each coefficient.
  confint(model_additive)
))

# Calculate confidence intervals for the goals-scored model's coefficients.
ci <- confint(model_additive)

# Calculate the home-to-away rate ratio from the home/away coefficient.
home_RR <- exp(
  -coef(model_additive)["home_awayAway"]
)

# Calculate the matching confidence interval, reversing the order of its limits.
home_CI <- exp(
  -rev(ci["home_awayAway", ])
)

# Display the home-to-away rate ratio for goals scored.
home_RR

# Display the 95% confidence interval for that home-to-away rate ratio.
home_CI

# Calculate the rate ratio for a ten-place increase in opponent rank.
rank_RR <- exp(
  10 * coef(model_additive)["rank_c"]
)

# Calculate the 95% confidence interval for the ten-place rank comparison.
rank_CI <- exp(
  10 * ci["rank_c", ]
)

# Display the ten-place opponent-rank rate ratio for goals scored.
rank_RR

# Display its 95% confidence interval.
rank_CI

# Calculate rate ratios and 95% confidence intervals for the goals-conceded coefficients.
exp(cbind(
  RR = coef(model_conceded_add),
  confint(model_conceded_add)
))

# Calculate confidence intervals for the goals-conceded model's coefficients.
ci_conceded <- confint(model_conceded_add)

# Calculate the home-to-away rate ratio for goals conceded.
home_RR_conceded <- exp(
  -coef(model_conceded_add)["home_awayAway"]
)

# Calculate the confidence interval for the home-to-away goals-conceded comparison.
home_CI_conceded <- exp(
  -rev(ci_conceded["home_awayAway", ])
)

# Display the goals-conceded home-to-away rate ratio.
home_RR_conceded

# Display its 95% confidence interval.
home_CI_conceded

# Calculate the rate ratio for a ten-place increase in opponent rank for goals conceded.
rank_RR_conceded <- exp(
  10 * coef(model_conceded_add)["rank_c"]
)

# Calculate the confidence interval for that ten-place rank comparison.
rank_CI_conceded <- exp(
  10 * ci_conceded["rank_c", ]
)

# Display the ten-place opponent-rank rate ratio for goals conceded.
rank_RR_conceded

# Display its 95% confidence interval.
rank_CI_conceded


#########################################
# 3(b). PREDICT EXPECTED GOALS
#########################################

# Calculate the average opponent rank so the new scenarios use the same centring as the model.
mean_rank <- mean(matches$opponent_rank)

# Create a small dataset containing the two match situations we want to predict.
new_matches <- data.frame(
  home_away = factor(
    c("Home", "Away"),
    levels = c("Home", "Away")
  ),
  # Convert the champions' and bottom club's ranks using the original average rank.
  rank_c = c(
    # Centre rank 1, representing the champions.
    1 - mean_rank,
    # Centre rank 24, representing the bottom club.
    24 - mean_rank
  )
)

# Predict expected goals scored for the two hypothetical match situations.
predict(
  model_additive,
  newdata = new_matches,
  type = "response"
)

# Predict expected goals conceded for the same two hypothetical match situations.
predict(
  model_conceded_add,
  newdata = new_matches,
  type = "response"
)


############################################################
# END OF SCRIPT
#
# Main objects created:
# matches                 = imported and prepared match data
# model_additive          = selected Poisson model for goals scored
# model_conceded_add      = selected Poisson model for goals conceded
# model_no_outlier        = goals-scored model without the 8-0 match
# model_quasi             = quasi-Poisson model for goals scored
# model_conceded_quasi    = quasi-Poisson model for goals conceded
# new_matches             = the two hypothetical prediction scenarios
############################################################

