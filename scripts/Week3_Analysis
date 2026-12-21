# League players: exploratory data analysis
players <- read.csv("league_players.csv")

# Initial exploration
head(players)
str(players)
summary(players)
dim(players)
colSums(is.na(players))
sum(duplicated(players))
players$team <- as.factor(players$team)
players$position <- as.factor(players$position)

# Injury rates
table(players$injured)
prop.table(table(players$injured))
aggregate(injured ~ prev_injuries, data = players, FUN = mean)
aggregate(injured ~ training_load, data = players, FUN = mean)
aggregate(injured ~ position, data = players, FUN = mean)
aggregate(injured ~ team, data = players, FUN = mean)

# Compare injured and non-injured players
aggregate(cbind(age, minutes_played, training_load, prev_injuries, bmi) ~ injured,
          data = players, FUN = mean)

# Exploratory plots
barplot(tapply(players$injured, players$prev_injuries, mean),
        xlab = "Number of previous injuries", ylab = "Proportion injured",
        main = "Injury rate by previous injuries")
barplot(tapply(players$injured, players$training_load, mean),
        xlab = "Training load", ylab = "Proportion injured",
        main = "Injury rate by training load")
barplot(tapply(players$injured, players$position, mean),
        xlab = "Position", ylab = "Proportion injured",
        main = "Injury rate by position")
boxplot(age ~ injured, data = players, xlab = "Injury status",
        ylab = "Age", names = c("Not injured", "Injured"))
boxplot(bmi ~ injured, data = players, xlab = "Injury status",
        ylab = "BMI", names = c("Not injured", "Injured"))
boxplot(minutes_played ~ injured, data = players, xlab = "Injury status",
        ylab = "Minutes played", names = c("Not injured", "Injured"))

# Full logistic regression model (excluding team)
glm.fit1 <- glm(injured ~ age + minutes_played + training_load +
                  prev_injuries + bmi + position,
                family = binomial(link = "logit"), data = players)
summary(glm.fit1)

# Odds ratios and 95% confidence intervals
exp(coef(glm.fit1))
exp(confint.default(glm.fit1))

# Likelihood ratio tests
drop1(glm.fit1, test = "Chisq")
Lambda <- glm.fit1$null.deviance - glm.fit1$deviance
df <- glm.fit1$df.null - glm.fit1$df.residual
1 - pchisq(Lambda, df)

# Reduced additive model
glm.add <- glm(injured ~ age + training_load + prev_injuries,
               family = binomial(link = "logit"), data = players)
summary(glm.add)
anova(glm.add, glm.fit1, test = "Chisq")
exp(coef(glm.add))
exp(confint.default(glm.add))
