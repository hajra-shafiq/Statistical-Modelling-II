#Analysis 3: Does the club matter?
#league_players.csv: 620 players in 24 clubs, response injured (1 = yes, 0 = no)

library(lme4)
players <- read.csv("league_players.csv", stringsAsFactors = TRUE)

#injury proportion by club (proportions, as clubs differ in size)
club.prop <- tapply(players$injured, players$team, mean)
round(sort(club.prop), 3)
p.league <- mean(players$injured)

#is Grantwick (12 of 27 injured) unusual? Bonferroni over 24 clubs
p.grant <- 1 - pbinom(11, 27, p.league)
round(c(p.grant, min(1, 24 * p.grant)), 4)

#do clubs with high injury rates have riskier players? (n = 24 clubs)
club.means <- aggregate(cbind(age, training_load, prev_injuries) ~ team,
                        data = players, mean)
cor.test(club.prop, club.means$training_load)
cor.test(club.prop, club.means$age)
cor.test(club.prop, club.means$prev_injuries)

#chi-squared test of independence; H0: injury is independent of club
#expected counts are small, so the p-value is also simulated
club.chisq <- chisq.test(table(players$team, players$injured), correct = FALSE)
club.chisq
range(club.chisq$expected[, "1"])
set.seed(6134)
chisq.test(table(players$team, players$injured),
           simulate.p.value = TRUE, B = 10000)

#player model from Analysis 1
fit.glm <- glm(injured ~ age + training_load + prev_injuries,
               family = binomial, data = players)

#club as a fixed factor; H0: all 23 club effects are zero
fit.fixed <- glm(injured ~ age + training_load + prev_injuries + team,
                 family = binomial, data = players)
anova(fit.glm, fit.fixed, test = "Chisq")

#club as a random intercept: b_i ~ N(0, sigma_b^2)
fit.glmer <- glmer(injured ~ age + training_load + prev_injuries + (1 | team),
                   family = binomial, data = players)
summary(fit.glmer)
isSingular(fit.glmer)   #TRUE: sigma_b is estimated as exactly 0

#H0: sigma_b^2 = 0 lies on the boundary, so the chi-squared(1) p-value is halved
#(a statistic of 0 gives p = 1)
anova(fit.glmer, fit.glm)
Lambda <- max(0, as.numeric(2 * (logLik(fit.glmer) - logLik(fit.glm))))
ifelse(Lambda > 0, 0.5 * (1 - pchisq(Lambda, 1)), 1)

#club random intercept with no player characteristics
fit.null <- glm(injured ~ 1, family = binomial, data = players)
fit.glmer0 <- glmer(injured ~ 1 + (1 | team), family = binomial, data = players)
anova(fit.glmer0, fit.null)
#shrunk club estimates (taken before profiling, which alters the fit)
blups <- ranef(fit.glmer0)$team[, 1]
Lambda0 <- max(0, as.numeric(2 * (logLik(fit.glmer0) - logLik(fit.null))))
0.5 * (1 - pchisq(Lambda0, 1))

#between-club SD with 95% profile intervals, and as odds ratios (+1 SD club)
sigma.b0 <- sqrt(VarCorr(fit.glmer0)$team[1])
sigma.b <- sqrt(VarCorr(fit.glmer)$team[1])
ci.b0 <- confint(fit.glmer0, parm = "theta_", method = "profile")
ci.b <- confint(fit.glmer, parm = "theta_", method = "profile")
round(rbind(club.only = c(sigma.b0, ci.b0), players = c(sigma.b, ci.b)), 3)
round(exp(rbind(club.only = c(sigma.b0, ci.b0), players = c(sigma.b, ci.b))), 2)

#do the player effects change once club is allowed for?
round(cbind(glm = coef(fit.glm), fixed = coef(fit.fixed)[1:4],
            glmer = fixef(fit.glmer)), 3)
#training-load odds ratio per 1-point increase, with 95% Wald intervals
round(exp(cbind(coef(fit.glm), confint.default(fit.glm))["training_load", ]), 2)
round(exp(cbind(coef(fit.fixed),
                confint.default(fit.fixed))["training_load", ]), 2)

#Ashford: observed injuries against the number expected from its players
ash <- players$team == "Ashford United"
c(n = sum(ash), observed = sum(players$injured[ash]),
  expected = round(sum(fitted(fit.glm)[ash]), 2))

#shrinkage: club-only random-effect predictions against centred
#fixed-factor club estimates
fit.fixed0 <- glm(injured ~ team, family = binomial, data = players)
fixed.club <- c(0, coef(fit.fixed0)[-1])
names(fixed.club) <- levels(players$team)
fixed.club <- fixed.club - mean(fixed.club)
round(cbind(fixed = fixed.club, shrunk = blups, prop = club.prop), 3)
round(c(sd(fixed.club), sd(blups)), 2)
round(exp(max(blups)), 2)   #Grantwick against an average club

#Figure 1: (a) injury proportion by club with Ashford highlighted,
#(b) normal Q-Q plot of the shrunk club estimates, (c) shrinkage
ord <- order(club.prop)
par(mfrow = c(1, 3), mar = c(3.6, 3.8, 1.6, 0.6), mgp = c(2.2, 0.7, 0))
plot(1:24, club.prop[ord], type = "h", lwd = 3, ylim = c(0, 0.5), main = "(a)",
     col = ifelse(names(club.prop)[ord] == "Ashford United", "red", "black"),
     xlab = "Club (ranked)", ylab = "Proportion injured")
abline(h = p.league, lty = 2)
text(24, 0.47, "Grantwick", pos = 2, cex = 0.8)
text(which(names(club.prop)[ord] == "Ashford United"), 0.2, "Ashford",
     col = "red", pos = 3, cex = 0.8)
qqnorm(blups, main = "(b)", ylab = "Shrunk club estimate (log odds)")
qqline(blups)
plot(fixed.club, blups, xlim = c(-1, 1.5), ylim = c(-1, 1.5), main = "(c)",
     xlab = "Unshrunk club estimate (log odds)",
     ylab = "Shrunk club estimate (log odds)")
abline(0, 1, lty = 2)
abline(h = 0, lty = 3)
par(mfrow = c(1, 1))
