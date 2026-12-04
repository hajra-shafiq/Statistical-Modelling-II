# Week 10 methods applied to data
# Players are clustered within teams, so we use team as the grouping factor.
# Response: minutes_played (continuous, so the normal lmer applies)
library(lme4)
library(lattice)
pdf("league_plots.pdf")

league <- read.csv("league_players.csv")
league$team <- factor(league$team)

# 1. random intercept only 
fit.null <- lmer(minutes_played ~ 1 + (1 | team), data = league)
summary(fit.null)
ranef(fit.null)      # BLUPs for each team

# 2. random intercept and random slope for training_load 
fit.lmer <- lmer(minutes_played ~ training_load + (training_load | team), data = league)
summary(fit.lmer)

# random intercept only
fit.lmer2 <- lmer(minutes_played ~ training_load + (1 | team), data = league)
summary(fit.lmer2)

# do we need the varying slopes?
anova(fit.lmer, fit.lmer2)

# 3. conditional and marginal fitted values (random-intercept model) 
fitted_cond <- fitted(fit.lmer2)
re <- ranef(fit.lmer2)$team[ , "(Intercept)"]
fitted_marg <- fitted_cond - re[league$team]
head(cbind(fitted_cond, fitted_marg))

# 4. diagnostics (random-intercept model, or the slope model if kept) ----
fit <- fit.lmer2
xyplot(residuals(fit) ~ team, league, type = "p", xlab = "Team", ylab = "Residuals",
       scales = list(x = list(rot = 90)))

PearsonRes <- residuals(fit, type = "pearson")
FittedVals <- fitted(fit)
xyplot(PearsonRes ~ FittedVals, type = "p",
       xlab = "Fitted values", ylab = "Pearson residuals")

qqnorm(PearsonRes, xlab = "Theoretical quantiles", ylab = "Pearson residuals")
qqline(PearsonRes)

qqnorm(ranef(fit)$team[, "(Intercept)"], main = "QQ-plot: Intercepts")
qqline(ranef(fit)$team[, "(Intercept)"])
