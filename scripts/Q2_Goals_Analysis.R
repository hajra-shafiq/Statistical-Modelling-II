# ============================================================
# MTH6134 Group Project - Question 2
# Goals scored and conceded by venue and opponent rank
#
# Instructions:
# 1. Open Statistical-Modelling-II.Rproj.
# 2. Open this script from the scripts folder.
# 3. Click Source.
#
# Uses base R only.
# All fixtures remain in the main analyses.
# ============================================================


# 1. Import and explore the data -------------------------------

matches <- read.csv("data/raw/ashford_matches.csv")

# Away is the reference category.
matches$home_away <- factor(
  matches$home_away,
  levels = c("Away", "Home")
)

# Check that the variables used in the models have no missing values.
stopifnot(
  !anyNA(matches[c(
    "home_away", "goals_scored",
    "goals_conceded", "opponent_rank"
  )])
)

cat("\nMATCHES BY VENUE\n")
print(table(matches$home_away))

cat("\nOBSERVED AVERAGE GOALS BY VENUE\n")
print(aggregate(
  cbind(goals_scored, goals_conceded) ~ home_away,
  data = matches,
  FUN = mean
))

# Check whether home and away fixtures have the same mix of ranks.
cat("\nOPPONENT RANK BY VENUE\n")
print(with(matches, table(opponent_rank, home_away)))


# 2. Functions for repeated calculations -----------------------

# Produce expected-goal ratios and approximate 95% intervals.
# Poisson: normal Wald intervals.
# Quasi-Poisson: t-based intervals using residual degrees of freedom.
ratio_table <- function(model, label, use_t = FALSE) {
  
  coefficient_names <- c("home_awayHome", "opponent_rank")
  estimates <- coef(model)[coefficient_names]
  standard_errors <-
    sqrt(diag(vcov(model)))[coefficient_names]
  
  critical <- if (use_t) {
    qt(0.975, df = df.residual(model))
  } else {
    qnorm(0.975)
  }
  
  data.frame(
    model = label,
    comparison = c(
      "Home versus Away",
      "Per additional rank place"
    ),
    ratio = exp(estimates),
    lower_95 = exp(estimates - critical * standard_errors),
    upper_95 = exp(estimates + critical * standard_errors),
    row.names = NULL
  )
}


# Print dispersion and influence summaries and draw diagnostic plots.
# The Cook's-distance threshold is the lecturer's screening rule,
# not a formal test or an automatic reason to delete a match.
diagnostics <- function(model, label) {
  
  cook <- cooks.distance(model)
  
  threshold <- 8 / (
    nobs(model) - 2 * length(coef(model))
  )
  
  dispersion <-
    sum(residuals(model, type = "pearson")^2) /
    df.residual(model)
  
  cat("\nDIAGNOSTICS:", label, "\n")
  
  print(c(
    pearson_dispersion = dispersion,
    maximum_cooks_distance = max(cook),
    cooks_screening_threshold = threshold
  ))
  
  cat("Match rows exceeding the Cook's-distance threshold:\n")
  flagged <- which(cook > threshold)
  
  if (length(flagged)) {
    print(flagged)
  } else {
    cat("None\n")
  }
  
  old_par <- par(
    mfrow = c(1, 2),
    mar = c(4, 4, 3, 1)
  )
  
  plot(
    fitted(model),
    residuals(model, type = "deviance"),
    xlab = "Fitted expected goals",
    ylab = "Deviance residuals",
    main = label
  )
  abline(h = 0, col = "red", lty = 2)
  
  plot(
    cook,
    type = "h",
    ylim = c(0, 1.1 * max(cook, threshold)),
    xlab = "Match row number",
    ylab = "Cook's distance",
    main = label
  )
  abline(h = threshold, col = "red", lty = 2)
  
  par(old_par)
}


# 3. Goals scored: fit and compare Poisson models ---------------

# The log link models expected counts without logging observed scores.
# Additive rank assumes a constant multiplier per additional rank place.
goals_model <- glm(
  goals_scored ~ home_away,
  family = poisson(link = "log"),
  data = matches
)

goals_rank_model <- glm(
  goals_scored ~ home_away + opponent_rank,
  family = poisson(link = "log"),
  data = matches
)

# The interaction allows the home-away ratio to vary with rank.
goals_interaction_model <- glm(
  goals_scored ~ home_away * opponent_rank,
  family = poisson(link = "log"),
  data = matches
)

cat("\nGOALS SCORED: VENUE-ONLY MODEL\n")
print(summary(goals_model))

cat("\nGOALS SCORED: ADDITIVE MODEL\n")
print(summary(goals_rank_model))

cat("\nSCORING: DOES ADDING RANK IMPROVE FIT?\n")
print(anova(
  goals_model,
  goals_rank_model,
  test = "Chisq"
))

cat("\nSCORING: DOES ADDING THE INTERACTION IMPROVE FIT?\n")
print(anova(
  goals_rank_model,
  goals_interaction_model,
  test = "Chisq"
))

# Rank improves fit; the interaction is not supported.
# Retain the additive form.
diagnostics(goals_model, "Scored: venue only")
diagnostics(goals_rank_model, "Scored: venue + rank")


# 4. Scoring sensitivity: the eight-goal match ------------------

# Identify the observation by score rather than assuming its row number.
eight_goal_row <- which(matches$goals_scored == 8)
stopifnot(length(eight_goal_row) == 1)

cat("\nEIGHT-GOAL MATCH: OBSERVED AND FITTED COUNTS\n")
print(data.frame(
  row = eight_goal_row,
  matches[eight_goal_row, c(
    "home_away", "opponent_rank", "goals_scored"
  )],
  fitted_venue = fitted(goals_model)[eight_goal_row],
  fitted_adjusted = fitted(goals_rank_model)[eight_goal_row],
  row.names = NULL
))

# Temporary exclusions assess sensitivity only.
# The original dataset and main models remain unchanged.
goals_without_match8 <- update(
  goals_model,
  data = matches[-eight_goal_row, ]
)

goals_rank_without8 <- update(
  goals_rank_model,
  data = matches[-eight_goal_row, ]
)

cat("\nVENUE-ONLY SCORING RATIOS: WITH AND WITHOUT THIS MATCH\n")
print(c(
  all_matches = exp(unname(
    coef(goals_model)["home_awayHome"]
  )),
  without_eight_goal_match = exp(unname(
    coef(goals_without_match8)["home_awayHome"]
  ))
))

cat("\nADJUSTED SCORING RATIOS WITHOUT THE EIGHT-GOAL MATCH\n")
print(ratio_table(
  goals_rank_without8,
  "Scored: without eight-goal match"
))

# The adjusted estimates decrease and both sensitivity intervals include 1.
# Retain all fixtures in the main model and report this sensitivity.


# 5. Goals conceded: fit and compare Poisson models -------------

conceded_model <- glm(
  goals_conceded ~ home_away,
  family = poisson(link = "log"),
  data = matches
)

conceded_rank_model <- glm(
  goals_conceded ~ home_away + opponent_rank,
  family = poisson(link = "log"),
  data = matches
)

conceded_interaction_model <- glm(
  goals_conceded ~ home_away * opponent_rank,
  family = poisson(link = "log"),
  data = matches
)

cat("\nGOALS CONCEDED: VENUE-ONLY MODEL\n")
print(summary(conceded_model))

cat("\nGOALS CONCEDED: ADDITIVE MODEL\n")
print(summary(conceded_rank_model))

cat("\nCONCEDING: DOES ADDING RANK IMPROVE FIT?\n")
print(anova(
  conceded_model,
  conceded_rank_model,
  test = "Chisq"
))

cat("\nCONCEDING: DOES ADDING THE INTERACTION IMPROVE FIT?\n")
print(anova(
  conceded_rank_model,
  conceded_interaction_model,
  test = "Chisq"
))

diagnostics(conceded_model, "Conceded: venue only")
diagnostics(conceded_rank_model, "Conceded: venue + rank")


# 6. Quasi-Poisson sensitivity for goals conceded ---------------

# Underdispersion was observed in the conceding models.
# Quasi-Poisson allows Var(Y | X) = phi * mean.
# Coefficients and fitted means stay unchanged; uncertainty changes.
# This is a sensitivity analysis, not a search for smaller p-values.
conceded_quasi_venue <- glm(
  goals_conceded ~ home_away,
  family = quasipoisson(link = "log"),
  data = matches
)

conceded_quasi_model <- glm(
  goals_conceded ~ home_away + opponent_rank,
  family = quasipoisson(link = "log"),
  data = matches
)

conceded_quasi_interaction <- glm(
  goals_conceded ~ home_away * opponent_rank,
  family = quasipoisson(link = "log"),
  data = matches
)

cat("\nGOALS CONCEDED: QUASI-POISSON SENSITIVITY MODEL\n")
print(summary(conceded_quasi_model))

# Use F comparisons because dispersion is estimated.
cat("\nQUASI-POISSON: CONTRIBUTION OF RANK\n")
print(anova(
  conceded_quasi_venue,
  conceded_quasi_model,
  test = "F"
))

cat("\nQUASI-POISSON: CONTRIBUTION OF THE INTERACTION\n")
print(anova(
  conceded_quasi_model,
  conceded_quasi_interaction,
  test = "F"
))

# Rank remains supported; the interaction remains unsupported.
# The evidence for venue depends on the variance assumption.


# 7. Combined report results table -----------------------------

# Each ratio adjusts for the other predictor.
# Larger rank numbers represent lower-ranked opponents.
q2_results <- rbind(
  ratio_table(
    goals_rank_model,
    "Scored: Poisson"
  ),
  ratio_table(
    conceded_rank_model,
    "Conceded: Poisson"
  ),
  ratio_table(
    conceded_quasi_model,
    "Conceded: quasi-Poisson sensitivity",
    use_t = TRUE
  )
)

# Preserve unrounded results; round only the display table.
q2_results_display <- q2_results
numeric_columns <- c("ratio", "lower_95", "upper_95")

q2_results_display[numeric_columns] <-
  round(q2_results[numeric_columns], 3)

cat("\nQ2 RESULTS: ADJUSTED RATIOS AND 95% INTERVALS\n")
print(q2_results_display, row.names = FALSE)


# 8. Report figure: observations and fitted expected counts -----

# Curves show expected counts, not exact scores or uncertainty intervals.
# The quasi-Poisson conceding model has the same fitted means.
prediction_data <- expand.grid(
  opponent_rank = seq(
    min(matches$opponent_rank),
    max(matches$opponent_rank),
    length.out = 100
  ),
  home_away = levels(matches$home_away)
)

prediction_data$goals_scored <- predict(
  goals_rank_model,
  newdata = prediction_data,
  type = "response"
)

prediction_data$goals_conceded <- predict(
  conceded_rank_model,
  newdata = prediction_data,
  type = "response"
)

old_par <- par(
  mfrow = c(1, 2),
  mar = c(4, 4, 3, 1)
)

for (response in c("goals_scored", "goals_conceded")) {
  
  label <- if (response == "goals_scored") {
    "Goals scored"
  } else {
    "Goals conceded"
  }
  
  plot(
    matches$opponent_rank,
    matches[[response]],
    col = ifelse(
      matches$home_away == "Home", "blue", "darkorange"
    ),
    pch = ifelse(matches$home_away == "Home", 16, 17),
    xlab = "Opponent rank (larger = lower-ranked)",
    ylab = label,
    main = label,
    ylim = range(c(
      0,
      matches[[response]],
      prediction_data[[response]]
    ))
  )
  
  for (venue in c("Away", "Home")) {
    
    selected <- prediction_data$home_away == venue
    
    lines(
      prediction_data$opponent_rank[selected],
      prediction_data[[response]][selected],
      col = if (venue == "Home") "blue" else "darkorange",
      lty = if (venue == "Home") 1 else 2,
      lwd = 2
    )
  }
  
  legend(
    if (response == "goals_scored") "topleft" else "topright",
    legend = c("Home", "Away"),
    col = c("blue", "darkorange"),
    pch = c(16, 17),
    lty = c(1, 2),
    bty = "n"
  )
}

par(old_par)


# 9. Interpretation and limitations ----------------------------

# The additive models suggest higher expected scoring and lower
# expected conceding at home and against lower-ranked opponents.
# Neither response provides sufficient evidence for an interaction.
#
# Scoring estimates and evidence are sensitive to the eight-goal match.
# Conceding uncertainty is sensitive to the variance assumption.
#
# These are observational associations, not established causal effects.
# Rank is treated as having a linear association with log expected goals.
# Final rank is retrospective and is not a pre-season predictor.
# Fixtures are assumed independent; this assumption is not verified.
# Small counts limit simple chi-squared overall goodness-of-fit tests.
# Predictive performance on new fixtures has not been assessed.
