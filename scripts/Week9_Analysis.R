# Week 9 - Specialised models: league players
players <- read.csv("data/raw/league_players.csv")
players$team <- factor(players$team)
players$position <- factor(players$position)
stopifnot(all(players$injured %in% c(0, 1)))

# 1. Conditional logistic regression (Week 9: clogit)
# Stratify by team to compare players within the same team.
# These are team strata, not individually matched pairs.
library(survival)
print(with(players, table(team, injured)))
fit.team <- clogit(injured ~ age + training_load + prev_injuries +
                    strata(team), data = players, method = 'exact')
print(summary(fit.team))
print(exp(coef(fit.team)))
print(exp(confint(fit.team)))

# Compare with an ordinary logistic regression using the same predictors.
fit.glm <- glm(injured ~ age + training_load + prev_injuries,
               family = binomial, data = players)
print(summary(fit.glm))
print(cbind(ordinary_OR = exp(coef(fit.glm)[names(coef(fit.team))]),
            conditional_OR = exp(coef(fit.team))))

# 2. Proportional odds model (Week 9: polr)
# Secondary exploratory question: is age associated with the ordered
# number of previous injuries? This is NOT a model of current injury.
library(MASS)
players$previous_ordered <- ordered(players$prev_injuries)
print(table(players$previous_ordered))
fit.ordinal <- polr(previous_ordered ~ age, data = players,
                    method = 'logistic', Hess = TRUE)
print(summary(fit.ordinal))
print(exp(coef(fit.ordinal)))
se <- sqrt(diag(vcov(fit.ordinal)))[names(coef(fit.ordinal))]
print(exp(cbind(lower = coef(fit.ordinal) - 1.96 * se,
                upper = coef(fit.ordinal) + 1.96 * se)))
new.players <- data.frame(age = seq(min(players$age), max(players$age)))
pr <- predict(fit.ordinal, newdata = new.players, type = 'probs')
print(cbind(new.players, round(pr, 3)))
matplot(new.players$age, pr, type = 'l', lty = 1,
        xlab = 'Age', ylab = 'Estimated probability',
        main = 'Previous injury categories by age')
legend('topright', legend = colnames(pr), col = seq_len(ncol(pr)),
       lty = 1, title = 'Previous injuries')

# McNemar: not applicable (no paired binary measurements).
# Bradley-Terry: not applicable (no head-to-head results).
# Multinomial regression is unnecessary for the binary injury outcome.
# The ordinal model assumes proportional odds; this is not verified here.

