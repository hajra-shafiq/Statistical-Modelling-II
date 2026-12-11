############################################################
# STATISTICAL MODELLING PROJECT: ASHFORD FOOTBALL MATCHES
# This script follows the analysis in the Notion project.
# Each comment immediately above a command explains what
# that command does in straightforward, everyday language.
############################################################


############################
# 0. IMPORT AND PREPARE DATA
############################

# Open a file-selection window so you can choose the match data file.
matches <- read.csv("data/raw/ashford_matches.csv")

# Display the column names so you can check that the file imported correctly.
names(matches)

# Show the first few rows so you can inspect the imported observations.
head(matches)

# Show each column's data type, such as numbers or text.
str(matches)

# Give a quick summary of the values in every column.
summary(matches)

# Tell R that home_away represents categories rather than ordinary text.
matches$home_away <- factor(
  # Use the home_away column from the imported dataset.
  matches$home_away,
  # Set Home as the first category and Away as the second category.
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
  # Compare goals_scored separately for each home_away category.
  goals_scored ~ home_away,
  # Tell R to use the matches dataset.
  data = matches,
  # Calculate the average within each category.
  FUN = mean
)

# Calculate how much goals scored vary between matches at home and away.
aggregate(
  # Compare goals_scored separately for each home_away category.
  goals_scored ~ home_away,
  # Tell R to use the matches dataset.
  data = matches,
  # Calculate the variance within each category.
  FUN = var
)

# Calculate the mean and variance together for each home/away category.
aggregate(
  # Group the goals_scored values according to home_away.
  goals_scored ~ home_away,
  # Tell R which dataset contains the variables.
  data = matches,
  # Return both the average and variance for each group.
  FUN = function(x) c(
    # Calculate the average number of goals in the group.
    mean = mean(x),
    # Calculate how spread out the goals are in the group.
    variance = var(x)
  )
)

# Draw a scatterplot showing goals scored against the opponent's final league rank.
plot(
  # Put opponent rank along the horizontal axis.
  matches$opponent_rank,
  # Put goals scored along the vertical axis.
  matches$goals_scored,
  # Give the horizontal axis a clear label.
  xlab = "Opponent Rank",
  # Give the vertical axis a clear label.
  ylab = "Goals Scored",
  # Add a title to the graph.
  main = "Goals Scored Against Opponent Rank",
  # Use solid circular points.
  pch = 19,
  # Colour home matches blue and away matches red.
  col = ifelse(matches$home_away == "Home", "blue", "red")
)

# Add a key to the graph explaining what the two colours represent.
legend(
  # Place the key in the top-left corner.
  "topleft",
  # List the two match categories.
  legend = c("Home", "Away"),
  # Match the key colours to the points on the graph.
  col = c("blue", "red"),
  # Use the same solid circular point symbol in the key.
  pch = 19
)

# Calculate the Pearson correlation between opponent rank and goals scored.
cor(matches$opponent_rank, matches$goals_scored)


#########################################
# 1(b). FIT THE FULL POISSON MODEL
#########################################

# Fit a Poisson regression model that includes home/away, opponent rank,
# and an interaction allowing the rank relationship to differ by venue.
model_full <- glm(
  # Explain goals scored using home_away, rank_c, and their interaction.
  goals_scored ~ home_away * rank_c,
  # Use a Poisson distribution with a logarithmic link.
  family = poisson(link = "log"),
  # Use the prepared match data.
  data = matches
)

# Display the estimated coefficients and statistical results for the full model.
summary(model_full)


#########################################
# 1(c). SELECT THE GOALS-SCORED MODEL
#########################################

# Fit a model with home/away and opponent rank, but no interaction.
model_additive <- glm(
  # Include the two explanatory variables as separate effects.
  goals_scored ~ home_away + rank_c,
  # Use a Poisson distribution with a logarithmic link.
  family = poisson(link = "log"),
  # Use the prepared match data.
  data = matches
)

# Compare the additive model with the full model to test whether the interaction helps.
anova(
  # Supply the simpler model first.
  model_additive,
  # Supply the model that also includes the interaction.
  model_full,
  # Use a chi-squared likelihood ratio test for the comparison.
  test = "Chisq"
)

# Fit a model that uses only home/away status to explain goals scored.
model_home <- glm(
  # Include home_away but leave opponent rank out.
  goals_scored ~ home_away,
  # Use a Poisson distribution with a logarithmic link.
  family = poisson(link = "log"),
  # Use the prepared match data.
  data = matches
)

# Test whether adding opponent rank improves the home/away-only model.
anova(
  # Start with the model containing home/away status only.
  model_home,
  # Compare it with the model containing both explanatory variables.
  model_additive,
  # Use a chi-squared likelihood ratio test.
  test = "Chisq"
)

# Fit a model that uses only opponent rank to explain goals scored.
model_rank <- glm(
  # Include rank_c but leave home_away out.
  goals_scored ~ rank_c,
  # Use a Poisson distribution with a logarithmic link.
  family = poisson(link = "log"),
  # Use the prepared match data.
  data = matches
)

# Test whether adding home/away status improves the rank-only model.
anova(
  # Start with the model containing opponent rank only.
  model_rank,
  # Compare it with the model containing both explanatory variables.
  model_additive,
  # Use a chi-squared likelihood ratio test.
  test = "Chisq"
)

# Display the coefficient estimates from the selected additive model.
coef(model_additive)


############################################################
# 1(d). CHECK MODEL FIT, DISPERSION AND INFLUENTIAL MATCHES
############################################################

# Display the full statistical summary of the selected goals-scored model.
summary(model_additive)

# Divide the model's residual deviance by its residual degrees of freedom.
# This gives a quick check of whether the model's remaining variation is unusual.
deviance(model_additive) /
  # Count the residual degrees of freedom used in that calculation.
  df.residual(model_additive)

# Add together the squared Pearson residuals from the selected model.
pearson <- sum(
  # Calculate each observation's Pearson residual and square it.
  residuals(model_additive, type = "pearson")^2
)

# Divide the Pearson residual total by the residual degrees of freedom.
dispersion <- pearson /
  # Use the model's residual degrees of freedom as the denominator.
  df.residual(model_additive)

# Print the Pearson dispersion estimate.
dispersion

# Display the match or matches in which Ashford scored exactly eight goals.
subset(
  # Search within the full matches dataset.
  matches,
  # Keep only rows where goals_scored equals eight.
  goals_scored == 8
)

# Calculate Cook's Distance for every match to assess how influential it is.
cooks <- cooks.distance(model_additive)

# Show the five largest Cook's Distance values, starting with the largest.
sort(cooks, decreasing = TRUE)[1:5]

# Plot the Cook's Distance values so unusually influential matches are easier to spot.
plot(
  # Use the Cook's Distance value for each match.
  cooks,
  # Draw vertical lines from the axis to each value.
  type = "h",
  # Give the graph a title.
  main = "Cook's Distance",
  # Label the vertical axis.
  ylab = "Cook's Distance"
)

# Add a horizontal reference line for the rough 4 divided by sample size guideline.
abline(
  # Calculate the guideline using the number of matches in the dataset.
  h = 4 / nrow(matches),
  # Draw the reference line in red.
  col = "red",
  # Use a dashed line so it is distinct from the plotted values.
  lty = 2
)

# Calculate standardised residuals to identify matches with unusually large errors.
rstandard(model_additive)

# Calculate leverage values to see which matches have unusual explanatory-variable values.
hatvalues(model_additive)

# Create a second dataset that excludes the specific 8-0 home match against rank 24.
# The original centred rank variable is kept unchanged for a fair comparison.
matches_no_outlier <- subset(
  # Start with the original match dataset.
  matches,
  # Keep every row except the match meeting all three conditions below.
  !(home_away == "Home" &
      goals_scored == 8 &
      opponent_rank == 24)
)

# Refit the additive Poisson model using the dataset without the 8-0 match.
model_no_outlier <- glm(
  # Keep the same two explanatory variables as in the original additive model.
  goals_scored ~ home_away + rank_c,
  # Continue using a Poisson distribution with a logarithmic link.
  family = poisson(link = "log"),
  # Use the dataset from which the unusual match was removed.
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
  # Calculate dispersion using all matches.
  original = sum(
    # Square and add the original model's Pearson residuals.
    residuals(model_additive, type = "pearson")^2
  ) / df.residual(model_additive),
  # Calculate dispersion using the dataset without the 8-0 match.
  without_outlier = sum(
    # Square and add the residuals from the model without the unusual match.
    residuals(model_no_outlier, type = "pearson")^2
  ) / df.residual(model_no_outlier)
)

# Fit a quasi-Poisson version of the original additive goals-scored model.
# This allows the variance to be a multiple of the mean rather than forcing equality.
model_quasi <- glm(
  # Use the same response and explanatory variables as the additive model.
  goals_scored ~ home_away + rank_c,
  # Use a quasi-Poisson distribution with a logarithmic link.
  family = quasipoisson(link = "log"),
  # Use all matches in the original dataset.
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
  # Compare goals_conceded separately for each home_away category.
  goals_conceded ~ home_away,
  # Use the prepared match dataset.
  data = matches,
  # Calculate the average within each category.
  FUN = mean
)

# Calculate how much goals conceded vary between home and away matches.
aggregate(
  # Compare goals_conceded separately for each home_away category.
  goals_conceded ~ home_away,
  # Use the prepared match dataset.
  data = matches,
  # Calculate the variance within each category.
  FUN = var
)

# Draw a scatterplot of goals conceded against the opponent's final league rank.
plot(
  # Put opponent rank along the horizontal axis.
  matches$opponent_rank,
  # Put goals conceded along the vertical axis.
  matches$goals_conceded,
  # Label the horizontal axis.
  xlab = "Opponent Rank",
  # Label the vertical axis.
  ylab = "Goals Conceded",
  # Add a title to the graph.
  main = "Goals Conceded Against Opponent Rank",
  # Use solid circular points.
  pch = 19,
  # Colour home matches blue and away matches red.
  col = ifelse(matches$home_away == "Home", "blue", "red")
)

# Add a key explaining which colour represents each match category.
legend(
  # Place the key in the top-left corner.
  "topleft",
  # Name the two categories.
  legend = c("Home", "Away"),
  # Use the same colours as the plotted points.
  col = c("blue", "red"),
  # Use solid circular symbols in the key.
  pch = 19
)


#########################################
# 2(b). FIT THE GOALS-CONCEDED MODELS
#########################################

# Fit the full Poisson model for goals conceded, including the interaction.
model_conceded_full <- glm(
  # Explain goals conceded using venue, opponent rank, and their interaction.
  goals_conceded ~ home_away * rank_c,
  # Use a Poisson distribution with a logarithmic link.
  family = poisson(link = "log"),
  # Use the prepared match dataset.
  data = matches
)

# Fit the additive Poisson model for goals conceded, without the interaction.
model_conceded_add <- glm(
  # Include home/away status and opponent rank as separate effects.
  goals_conceded ~ home_away + rank_c,
  # Use a Poisson distribution with a logarithmic link.
  family = poisson(link = "log"),
  # Use the prepared match dataset.
  data = matches
)


#########################################
# 2(c). SELECT THE GOALS-CONCEDED MODEL
#########################################

# Test whether the interaction improves the additive goals-conceded model.
anova(
  # Supply the additive model without the interaction.
  model_conceded_add,
  # Supply the full model with the interaction.
  model_conceded_full,
  # Use a chi-squared likelihood ratio test.
  test = "Chisq"
)

# Fit a goals-conceded model that includes only home/away status.
model_conceded_home <- glm(
  # Use home_away as the only explanatory variable.
  goals_conceded ~ home_away,
  # Use a Poisson distribution with a logarithmic link.
  family = poisson(link = "log"),
  # Use the prepared match dataset.
  data = matches
)

# Test whether adding opponent rank improves the home/away-only model.
anova(
  # Start with the model containing home/away status only.
  model_conceded_home,
  # Compare it with the additive model containing both variables.
  model_conceded_add,
  # Use a chi-squared likelihood ratio test.
  test = "Chisq"
)

# Fit a goals-conceded model that includes only opponent rank.
model_conceded_rank <- glm(
  # Use rank_c as the only explanatory variable.
  goals_conceded ~ rank_c,
  # Use a Poisson distribution with a logarithmic link.
  family = poisson(link = "log"),
  # Use the prepared match dataset.
  data = matches
)

# Test whether adding home/away status improves the rank-only model.
anova(
  # Start with the model containing opponent rank only.
  model_conceded_rank,
  # Compare it with the additive model containing both variables.
  model_conceded_add,
  # Use a chi-squared likelihood ratio test.
  test = "Chisq"
)

# Display the coefficient estimates from the selected goals-conceded model.
coef(model_conceded_add)


#########################################
# 2(d). CHECK UNDERDISPERSION
#########################################

# Add together the squared Pearson residuals from the goals-conceded model.
pearson_conceded <- sum(
  # Calculate each Pearson residual and square it.
  residuals(model_conceded_add, type = "pearson")^2
)

# Divide the Pearson residual total by the model's residual degrees of freedom.
dispersion_conceded <- pearson_conceded /
  # Use the residual degrees of freedom as the denominator.
  df.residual(model_conceded_add)

# Print the estimated dispersion for the goals-conceded model.
dispersion_conceded

# Fit a quasi-Poisson version of the additive goals-conceded model.
# This allows the variance to be scaled by an estimated dispersion value.
model_conceded_quasi <- glm(
  # Use goals conceded as the response and the same two explanatory variables.
  goals_conceded ~ home_away + rank_c,
  # Use a quasi-Poisson distribution with a logarithmic link.
  family = quasipoisson(link = "log"),
  # Use the prepared match dataset.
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

# Calculate the home-to-away rate ratio by reversing the away-versus-home coefficient.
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
  # Multiply the rank coefficient by ten to represent a ten-place difference.
  10 * coef(model_additive)["rank_c"]
)

# Display the rate ratio for scoring against an opponent ten places lower in the table.
rank_RR

# Calculate the ten-place opponent-rank rate ratio for goals conceded.
rank_RR_conceded <- exp(
  # Multiply the goals-conceded rank coefficient by ten.
  10 * coef(model_conceded_add)["rank_c"]
)

# Display the rate ratio for goals conceded against an opponent ten places lower.
rank_RR_conceded


#########################################
# 3(a). 95% CONFIDENCE INTERVALS
#########################################

# Calculate rate ratios and 95% confidence intervals for all goals-scored coefficients.
exp(cbind(
  # Label the exponentiated coefficient estimates as rate ratios.
  RR = coef(model_additive),
  # Add the lower and upper confidence limits for each coefficient.
  confint(model_additive)
))

# Calculate confidence intervals for the goals-scored model's coefficients.
ci <- confint(model_additive)

# Calculate the home-to-away rate ratio from the home/away coefficient.
home_RR <- exp(
  # Reverse the away-versus-home coefficient to get home versus away.
  -coef(model_additive)["home_awayAway"]
)

# Calculate the matching confidence interval, reversing the order of its limits.
home_CI <- exp(
  # Reverse the coefficient limits and exponentiate them.
  -rev(ci["home_awayAway", ])
)

# Display the home-to-away rate ratio for goals scored.
home_RR

# Display the 95% confidence interval for that home-to-away rate ratio.
home_CI

# Calculate the rate ratio for a ten-place increase in opponent rank.
rank_RR <- exp(
  # Multiply the rank coefficient by ten before exponentiating.
  10 * coef(model_additive)["rank_c"]
)

# Calculate the 95% confidence interval for the ten-place rank comparison.
rank_CI <- exp(
  # Multiply both confidence limits by ten and exponentiate them.
  10 * ci["rank_c", ]
)

# Display the ten-place opponent-rank rate ratio for goals scored.
rank_RR

# Display its 95% confidence interval.
rank_CI

# Calculate rate ratios and 95% confidence intervals for the goals-conceded coefficients.
exp(cbind(
  # Label the exponentiated goals-conceded coefficients as rate ratios.
  RR = coef(model_conceded_add),
  # Add the lower and upper confidence limits for each coefficient.
  confint(model_conceded_add)
))

# Calculate confidence intervals for the goals-conceded model's coefficients.
ci_conceded <- confint(model_conceded_add)

# Calculate the home-to-away rate ratio for goals conceded.
home_RR_conceded <- exp(
  # Reverse the away-versus-home coefficient to get home versus away.
  -coef(model_conceded_add)["home_awayAway"]
)

# Calculate the confidence interval for the home-to-away goals-conceded comparison.
home_CI_conceded <- exp(
  # Reverse the order of the coefficient limits and exponentiate them.
  -rev(ci_conceded["home_awayAway", ])
)

# Display the goals-conceded home-to-away rate ratio.
home_RR_conceded

# Display its 95% confidence interval.
home_CI_conceded

# Calculate the rate ratio for a ten-place increase in opponent rank for goals conceded.
rank_RR_conceded <- exp(
  # Multiply the rank coefficient by ten before exponentiating.
  10 * coef(model_conceded_add)["rank_c"]
)

# Calculate the confidence interval for that ten-place rank comparison.
rank_CI_conceded <- exp(
  # Multiply both confidence limits by ten and exponentiate them.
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
  # Set the first scenario to Home and the second scenario to Away.
  home_away = factor(
    # List the venue for each of the two hypothetical matches.
    c("Home", "Away"),
    # Keep the category order consistent with the original dataset.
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
  # Use the selected additive model for goals scored.
  model_additive,
  # Supply the two hypothetical matches created above.
  newdata = new_matches,
  # Return predictions as expected goals, not on the logarithmic scale.
  type = "response"
)

# Predict expected goals conceded for the same two hypothetical match situations.
predict(
  # Use the selected additive model for goals conceded.
  model_conceded_add,
  # Supply the same two hypothetical matches.
  newdata = new_matches,
  # Return predictions as expected goals conceded, not on the logarithmic scale.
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

