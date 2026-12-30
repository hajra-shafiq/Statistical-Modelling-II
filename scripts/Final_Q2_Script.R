# ============================================================
# MTH6134 - Q2: Nathan and Rafael
# How are venue and opponent rank associated with
# Ashford's goals scored and conceded?
#
# Open Statistical-Modelling-II.Rproj before running.
# Requires MASS for Poisson profile-likelihood intervals.
# Tables and figures are saved in output/q2/.
# ============================================================


# 1. Import and explore ---------------------------------------

stopifnot(file.exists("data/raw/ashford_matches.csv"))

if (!requireNamespace("MASS", quietly = TRUE)) {
  stop("MASS is required.")
}

matches <- read.csv("data/raw/ashford_matches.csv")
stopifnot(!anyNA(matches))

matches$home_away <- factor(
  matches$home_away,
  levels = c("Away", "Home")
)

# One rank10 unit represents an opponent ten places lower.
mean_rank <- mean(matches$opponent_rank)
matches$rank10 <- (matches$opponent_rank - mean_rank) / 10

out <- file.path("output", "q2")
dir.create(out, recursive = TRUE, showWarnings = FALSE)

print(table(matches$home_away))
print(with(matches, table(opponent_rank, home_away)))

print(aggregate(
  cbind(goals_scored, goals_conceded) ~ home_away,
  matches,
  function(x) c(mean = mean(x), variance = var(x))
))


# 2. Fit and compare models -----------------------------------

# Away is the reference category.
# Additive models assume a constant Home/Away ratio across ranks.

scored_venue <- glm(
  goals_scored ~ home_away, poisson("log"), matches
)
scored_rank <- glm(
  goals_scored ~ rank10, poisson("log"), matches
)
scored_add <- glm(
  goals_scored ~ home_away + rank10, poisson("log"), matches
)
scored_int <- update(
  scored_add, . ~ home_away * rank10
)

conceded_venue <- glm(
  goals_conceded ~ home_away, poisson("log"), matches
)
conceded_rank <- glm(
  goals_conceded ~ rank10, poisson("log"), matches
)
conceded_add <- glm(
  goals_conceded ~ home_away + rank10, poisson("log"), matches
)
conceded_int <- update(
  conceded_add, . ~ home_away * rank10
)

cat("\nSCORING: add rank, add venue, add interaction\n")
print(anova(scored_venue, scored_add, test = "Chisq"))
print(anova(scored_rank, scored_add, test = "Chisq"))
print(anova(scored_add, scored_int, test = "Chisq"))

cat("\nCONCEDING: add rank, add venue, add interaction\n")
print(anova(conceded_venue, conceded_add, test = "Chisq"))
print(anova(conceded_rank, conceded_add, test = "Chisq"))
print(anova(conceded_add, conceded_int, test = "Chisq"))

# Retain additive forms; interactions are unsupported.
# Venue is the planned comparison, with uncertainty reported.
print(summary(scored_add))
print(summary(conceded_add))


# 3. Diagnostics ---------------------------------------------

# Thresholds flag observations for investigation, not deletion.
diagnostic_summary <- function(model) {
  
  cook <- cooks.distance(model)
  n <- nobs(model)
  p <- length(coef(model))
  
  data.frame(
    dispersion =
      sum(residuals(model, "pearson")^2) / df.residual(model),
    max_abs_standardised_residual =
      max(abs(rstandard(model))),
    max_leverage = max(hatvalues(model)),
    leverage_screen = 2 * p / n,
    max_cook = max(cook),
    cook_screen = 8 / (n - 2 * p),
    flagged_rows = paste(
      which(cook > 8 / (n - 2 * p)),
      collapse = ";"
    )
  )
}

models <- list(
  scored_venue = scored_venue,
  scored_add = scored_add,
  conceded_venue = conceded_venue,
  conceded_add = conceded_add
)

diagnostics <- do.call(
  rbind,
  lapply(models, diagnostic_summary)
)

cat("\nDIAGNOSTICS\n")
print(diagnostics)
write.csv(diagnostics, file.path(out, "diagnostics.csv"))

# Save residual plots at fixed dimensions.
png(
  file.path(out, "residuals.png"),
  width = 2200, height = 1800, res = 220
)

par(mfrow = c(2, 2), mar = c(4, 4, 3, 1))

for (label in names(models)) {
  model <- models[[label]]
  
  plot(
    fitted(model), residuals(model, "deviance"),
    main = label,
    xlab = "Fitted expected goals",
    ylab = "Deviance residual"
  )
  abline(h = 0, lty = 2)
}

dev.off()

# Discrete counts naturally create curved residual bands.
# Small-count chi-squared overall-fit approximations are unreliable.


# 4. Eight-goal scoring sensitivity ---------------------------

eight <- which(
  matches$home_away == "Home" &
    matches$opponent_rank == 24 &
    matches$goals_scored == 8
)

stopifnot(length(eight) == 1)

# Temporary exclusion; retain the original rank centring.
reduced <- matches[-eight, ]
scored_without8 <- update(scored_add, data = reduced)

cat("\nSCORING WITHOUT 8-0: add rank, add venue\n")

print(anova(
  update(scored_venue, data = reduced),
  scored_without8,
  test = "Chisq"
))

print(anova(
  update(scored_rank, data = reduced),
  scored_without8,
  test = "Chisq"
))

print(diagnostic_summary(scored_without8))

# All 46 fixtures remain in the main models.


# 5. Quasi-Poisson sensitivity for conceding -------------------

# Underdispersion was observed.
# Quasi-Poisson changes uncertainty, not the fitted expected counts.
conceded_quasi <- update(
  conceded_add,
  family = quasipoisson("log")
)

cat("\nQUASI-POISSON: add rank, add venue, add interaction\n")

print(anova(
  update(conceded_venue, family = quasipoisson("log")),
  conceded_quasi,
  test = "F"
))

print(anova(
  update(conceded_rank, family = quasipoisson("log")),
  conceded_quasi,
  test = "F"
))

print(anova(
  conceded_quasi,
  update(conceded_int, family = quasipoisson("log")),
  test = "F"
))

print(summary(conceded_quasi))


# 6. One results table ---------------------------------------

# Poisson: profile-likelihood confidence intervals.
# Quasi-Poisson: approximate t-based confidence intervals.
ratio_table <- function(model, label, quasi = FALSE) {
  
  terms <- c("home_awayHome", "rank10")
  b <- coef(model)[terms]
  
  if (quasi) {
    se <- sqrt(diag(vcov(model)))[terms]
    margin <- qt(0.975, df.residual(model)) * se
    ci <- cbind(b - margin, b + margin)
  } else {
    ci <- suppressMessages(confint(model, parm = terms))
  }
  
  data.frame(
    model = label,
    comparison = c("Home/Away", "Ten places lower"),
    ratio = exp(b),
    lower_95 = exp(ci[, 1]),
    upper_95 = exp(ci[, 2]),
    interval = if (quasi) "t-based" else "Profile likelihood",
    row.names = NULL
  )
}

results <- rbind(
  ratio_table(scored_add, "Scored: Poisson"),
  ratio_table(scored_without8, "Scored: without 8-0"),
  ratio_table(conceded_add, "Conceded: Poisson"),
  ratio_table(
    conceded_quasi,
    "Conceded: quasi sensitivity",
    quasi = TRUE
  )
)

cat("\nRATIOS AND 95% CONFIDENCE INTERVALS\n")
print(results, row.names = FALSE, digits = 4)

write.csv(
  results,
  file.path(out, "results.csv"),
  row.names = FALSE
)


# 7. Representative expected counts ---------------------------

# Include both venues against ranks 1 and 24.
scenarios <- expand.grid(
  home_away = levels(matches$home_away),
  opponent_rank = c(1, 24)
)

scenarios$rank10 <-
  (scenarios$opponent_rank - mean_rank) / 10

expected_counts <- function(model, label, quasi = FALSE) {
  
  p <- predict(
    model, scenarios,
    type = "link", se.fit = TRUE
  )
  
  critical <- if (quasi) {
    qt(0.975, df.residual(model))
  } else {
    qnorm(0.975)
  }
  
  data.frame(
    model = label,
    scenarios[c("home_away", "opponent_rank")],
    mean = exp(p$fit),
    lower_95 = exp(p$fit - critical * p$se.fit),
    upper_95 = exp(p$fit + critical * p$se.fit),
    row.names = NULL
  )
}

predictions <- rbind(
  expected_counts(scored_add, "Scored: Poisson"),
  expected_counts(conceded_add, "Conceded: Poisson"),
  expected_counts(
    conceded_quasi,
    "Conceded: quasi sensitivity",
    quasi = TRUE
  )
)

print(predictions, row.names = FALSE, digits = 4)

write.csv(
  predictions,
  file.path(out, "expected_counts.csv"),
  row.names = FALSE
)

# These are pointwise intervals for expected counts,
# not prediction intervals for individual match scores.


# 8. Report figure -------------------------------------------

png(
  file.path(out, "Q2_report_figure.png"),
  width = 3300, height = 1200, res = 250
)

par(mfrow = c(1, 3), mar = c(4.2, 4, 2.5, 1))

grid <- expand.grid(
  opponent_rank = seq(1, 24, length.out = 100),
  home_away = levels(matches$home_away)
)

grid$rank10 <- (grid$opponent_rank - mean_rank) / 10

for (response in c("goals_scored", "goals_conceded")) {
  
  model <- if (response == "goals_scored") {
    scored_add
  } else {
    conceded_add
  }
  
  title <- if (response == "goals_scored") {
    "(a) Goals scored"
  } else {
    "(b) Goals conceded"
  }
  
  mu <- predict(model, grid, type = "response")
  
  plot(
    matches$opponent_rank,
    matches[[response]],
    pch = ifelse(matches$home_away == "Home", 16, 1),
    col = ifelse(
      matches$home_away == "Home",
      "#1764AB", "#B34D00"
    ),
    ylim = c(0, max(matches[[response]], mu) + 0.5),
    xlab = "Opponent rank (larger = lower-ranked)",
    ylab = "Goals",
    main = title
  )
  
  for (venue in levels(matches$home_away)) {
    keep <- grid$home_away == venue
    
    lines(
      grid$opponent_rank[keep],
      mu[keep],
      lwd = 2,
      col = if (venue == "Home") "#1764AB" else "#B34D00",
      lty = if (venue == "Home") 1 else 2
    )
  }
  
  legend(
    if (response == "goals_scored") "topleft" else "topright",
    legend = c("Home", "Away"),
    pch = c(16, 1),
    lty = c(1, 2),
    col = c("#1764AB", "#B34D00"),
    bty = "n",
    cex = 0.85
  )
}

cook <- cooks.distance(scored_add)
cutoff <- 8 / (
  nobs(scored_add) - 2 * length(coef(scored_add))
)

plot(
  cook,
  type = "h",
  ylim = c(0, 1.1 * max(cook, cutoff)),
  xlab = "Match row number",
  ylab = "Cook's distance",
  main = "(c) Scoring influence"
)

abline(h = cutoff, col = "#B34D00", lty = 2)
text(eight, cook[eight], "8-0", pos = 3)

dev.off()


# Interpretation limits:
# Associations are observational; final rank is retrospective.
# Independent fixtures and a linear rank relationship on the
# log scale are assumed. Diagnostics do not prove model adequacy.
# Prediction on new matches was not evaluated.
# Overlapping mean intervals are not a formal test of a difference.

cat(
  "\nCompleted. Results and figures saved in",
  out,
  "\n"
)

