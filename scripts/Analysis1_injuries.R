# Analysis 1: Which players are most at risk of injury?
# Run from the Statistical-Modelling-II project root.
# One row per player; injury is coded 0/1.

players <- read.csv("data/raw/league_players.csv", stringsAsFactors = TRUE)
stopifnot(nrow(players) == 620L, !anyNA(players), sum(players$injured) == 115L,
          all(players$injured %in% 0:1), all(players$training_load %in% 1:5),
          all(players$prev_injuries %in% 0:4), length(unique(players$team)) == 24L)
players$position <- relevel(factor(players$position), ref = "DEF")
players$age_band <- cut(players$age, breaks = c(-Inf, 23, 27, Inf),
                        labels = c("17-23", "24-27", "28+"))
players$age_c <- players$age - 25

# Exploratory injury proportions and group sizes.
mean(players$injured)
table(players$age_band)
round(tapply(players$injured, players$position, mean), 3)
round(tapply(players$injured, players$training_load, mean), 3)
round(tapply(players$injured, players$prev_injuries, mean), 3)
round(tapply(players$injured, players$age_band, mean), 3)
round(tapply(players$injured, list(players$age_band, players$training_load), mean), 3)
table(players$age_band, players$training_load)

# Model selection: nested likelihood ratio comparisons.
fit.all <- glm(injured ~ age + training_load + prev_injuries + position +
                 bmi + minutes_played, family = binomial, data = players)
drop1(fit.all, test = "Chisq")
fit.main <- glm(injured ~ age + training_load + prev_injuries,
                family = binomial, data = players)
anova(fit.main, fit.all, test = "Chisq")
anova(fit.main, update(fit.main, . ~ age + factor(training_load) + prev_injuries),
      test = "Chisq")
anova(fit.main, update(fit.main, . ~ age + training_load + factor(prev_injuries)),
      test = "Chisq")
add1(fit.main, ~ . + age:training_load + age:prev_injuries +
       training_load:prev_injuries, test = "Chisq")

# Age-by-training-load interaction: continuous and banded alternatives.
fit.lin <- update(fit.main, . ~ . + age:training_load)
anova(fit.main, fit.lin, test = "Chisq")
fit.band <- glm(injured ~ age_band + training_load + prev_injuries,
                family = binomial, data = players)
fit.final <- glm(injured ~ age_band * training_load + prev_injuries,
                 family = binomial, data = players)
anova(fit.band, fit.final, test = "Chisq")
fit.quad <- glm(injured ~ (age_c + I(age_c^2)) * training_load + prev_injuries,
                family = binomial, data = players)
AIC(fit.main, fit.lin, fit.band, fit.final, fit.quad)
stopifnot(fit.final$converged, all(is.finite(coef(fit.final))))

# Grouped calibration (tied fitted probabilities stay together).
calibration <- function(fit) {
  p <- fitted(fit)
  y <- model.response(model.frame(fit))
  g <- cut(p, breaks = unique(quantile(p, 0:10 / 10)), include.lowest = TRUE)
  data.frame(predicted = as.numeric(tapply(p, g, mean)),
             observed = as.numeric(tapply(y, g, mean)),
             n = as.numeric(table(g)))
}
hosmer <- function(fit) {
  d <- calibration(fit)
  expected <- d$n * d$predicted
  observed <- d$n * d$observed
  HL <- sum((observed - expected)^2 / (expected * (1 - d$predicted)))
  df <- nrow(d) - 2
  c(HL = HL, df = df, p = pchisq(HL, df, lower.tail = FALSE))
}
round(rbind(additive = hosmer(fit.main), continuous = hosmer(fit.lin),
            banded = hosmer(fit.final), quadratic = hosmer(fit.quad)), 3)
# The banded model is interpretable and has favourable grouped calibration.
# The continuous interaction has lower AIC; age bands simplify interpretation.

# Reassess predictor terms under the retained interaction model.
drop1(fit.final, test = "Chisq")
anova(fit.final, update(fit.final, . ~ . + position + bmi + minutes_played),
      test = "Chisq")
anova(fit.final, update(fit.final, . ~ age_band * factor(training_load) + prev_injuries),
      test = "Chisq")
anova(fit.final, update(fit.final, . ~ age_band * training_load + factor(prev_injuries)),
      test = "Chisq")
add1(fit.final, ~ . + age_c + age_band:prev_injuries +
       training_load:prev_injuries, test = "Chisq")
summary(fit.final)

# Diagnostic screening: the ordinary residual-deviance chi-squared test
# is unsuitable for individual Bernoulli observations.
n <- nobs(fit.final)
p <- length(coef(fit.final))
r.pearson <- rstandard(fit.final, type = "pearson")
r.deviance <- rstandard(fit.final, type = "deviance")
h <- hatvalues(fit.final)
cook <- cooks.distance(fit.final)
h.limit <- 2 * p / n
cook.limit <- 8 / (n - 2 * p)
c(Pearson_gt3 = sum(abs(r.pearson) > 3), deviance_gt3 = sum(abs(r.deviance) > 3),
  max_leverage = max(h), high_leverage = sum(h > h.limit),
  max_Cook = max(cook), flagged = sum(cook > cook.limit))

# Sensitivity to all observations exceeding the Cook's distance threshold.
# The full-data model remains the final model.
influential <- which(cook > cook.limit)
stopifnot(length(influential) == 13L)
print(influential)
fit.sensitivity <- update(fit.final, data = players[-influential, ])
stopifnot(fit.sensitivity$converged,
          nobs(fit.sensitivity) == n - length(influential))
# Verify the report's description of the large Pearson residuals.
print(data.frame(row = which(abs(r.pearson) > 3),
                 injured = players$injured[abs(r.pearson) > 3],
                 fitted_risk = fitted(fit.final)[abs(r.pearson) > 3],
                 standardised_Pearson = r.pearson[abs(r.pearson) > 3]))

# Age-specific odds ratios and Wald intervals accounting for covariance.
load.or <- function(fit, int = NULL) {
  b <- coef(fit)
  V <- vcov(fit)
  est <- b["training_load"]
  var <- V["training_load", "training_load"]
  if (!is.null(int)) {
    est <- est + b[int]
    var <- var + V[int, int] + 2 * V["training_load", int]
  }
  exp(est + c(0, -1, 1) * qnorm(0.975) * sqrt(var))
}
load.table <- function(fit) {
  rbind("17-23" = load.or(fit),
        "24-27" = load.or(fit, "age_band24-27:training_load"),
        "28+" = load.or(fit, "age_band28+:training_load"))
}
round(load.table(fit.final), 3)
round(cbind(full = load.table(fit.final)[, 1],
            sensitivity = load.table(fit.sensitivity)[, 1]), 3)
round(exp(c(full = coef(fit.final)["prev_injuries"],
            sensitivity = coef(fit.sensitivity)["prev_injuries"])), 3)
# Previous injury: profile likelihood interval.
round(c(OR = exp(coef(fit.final)["prev_injuries"]),
        exp(confint(fit.final, parm = "prev_injuries"))), 3)

# Contrasting profiles that occur in the dataset.
new <- data.frame(age_band = factor(c("17-23", "28+"), levels = levels(players$age_band)),
                  training_load = c(1, 5), prev_injuries = c(0, 2))
matching <- mapply(function(a, l, h) {
  sum(players$age_band == a & players$training_load == l & players$prev_injuries == h)
}, as.character(new$age_band), new$training_load, new$prev_injuries)
stopifnot(all(matching > 0))
pred <- predict(fit.final, new, type = "link", se.fit = TRUE)
z <- qnorm(0.975)
round(cbind(matching, plogis(cbind(prob = pred$fit, lower = pred$fit - z * pred$se.fit,
                                  upper = pred$fit + z * pred$se.fit))), 3)

# Wilson intervals for observed injury proportions.
wilson <- function(k, n) {
  prop <- k / n
  den <- 1 + z^2 / n
  mid <- (prop + z^2 / (2 * n)) / den
  half <- z * sqrt(prop * (1 - prop) / n + z^2 / (4 * n^2)) / den
  cbind(lower = pmax(0, mid - half), upper = pmin(1, mid + half))
}

# Report figure: observed rates and mean fitted rates for the same players,
# previous-injury proportions, and grouped calibration.
obs <- tapply(players$injured, list(players$age_band, players$training_load), mean)
cell.n <- table(players$age_band, players$training_load)
mean.fit <- tapply(fitted(fit.final), list(players$age_band, players$training_load), mean)
prev.prop <- tapply(players$injured, players$prev_injuries, mean)
prev.n <- as.numeric(table(players$prev_injuries))
prev.ci <- wilson(round(prev.prop * prev.n), prev.n)
calib <- calibration(fit.final)
out <- "outputs/question_A_revision"
dir.create(out, recursive = TRUE, showWarnings = FALSE)
png(file.path(out, "injury_figure_report.png"), width = 2100, height = 700, res = 190)
par(mfrow = c(1, 3), mar = c(4, 4, 1.6, 0.7), mgp = c(2.3, 0.7, 0))
plot(NA, xlim = c(0.75, 5.25), ylim = c(0, 1), main = "(a)",
     xlab = "Training load", ylab = "Proportion injured", xaxt = "n")
axis(1, at = 1:5)
for (k in 1:3) {
  x <- 1:5 + (k - 2) * 0.08
  ci <- wilson(round(obs[k, ] * cell.n[k, ]), cell.n[k, ])
  segments(x, ci[, 1], x, ci[, 2], col = "grey40")
  points(x, obs[k, ], pch = c(1, 2, 19)[k])
  lines(x, mean.fit[k, ], lty = k)
}
legend("topleft", levels(players$age_band), pch = c(1, 2, 19), lty = 1:3,
       bty = "n", cex = 0.75)
plot(0:4, prev.prop, pch = 19, ylim = c(0, 0.75), main = "(b)",
     xlab = "Previous injuries", ylab = "Proportion injured")
segments(0:4, prev.ci[, 1], 0:4, prev.ci[, 2])
abline(h = mean(players$injured), lty = 2)
plot(calib$predicted, calib$observed, pch = 19, xlim = c(0, 0.65),
     ylim = c(0, 0.65), main = "(c)", xlab = "Mean predicted risk",
     ylab = "Observed injury proportion")
abline(0, 1, lty = 2)
dev.off()
