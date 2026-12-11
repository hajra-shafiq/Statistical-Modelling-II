# ============================================================
# MTH6134 Statistical Modelling II
# Week 2 - Introduction to Generalised Linear Models
# Group member: Hussain
#
# date: 19 October 2026
#
# Objective:
# Explore the GLM framework using the Midland Premier
# League datasets, comparing linear and logistic probability
# models and introducing the Poisson model for count data.
#
# Run from the shared RStudio project root.
# Dependencies: Base R.
# ============================================================
p <- read.csv('data/raw/league_players.csv')
m <- read.csv('data/raw/ashford_matches.csv')
stopifnot(nrow(p)==620,nrow(m)==46,!anyNA(p),!anyNA(m),all(p$injured %in% 0:1))
dir.create('outputs/week02',recursive=TRUE,showWarnings=FALSE)
str(p); str(m); print(summary(p)); print(summary(m))
# Different outcome types require different distributions and links.
print(table(p$injured)); print(mean(p$injured))
linear <- lm(injured ~ prev_injuries,data=p)
logistic <- glm(injured ~ prev_injuries,family=binomial(link='logit'),data=p)
null <- glm(injured ~ 1,family=binomial,data=p)
print(summary(logistic)); print(anova(null,logistic,test='Chisq'))
new <- data.frame(prev_injuries=0:4)
new$observed <- as.numeric(tapply(p$injured,p$prev_injuries,mean))
new$linear_probability <- predict(linear,new)
new$logistic_probability <- predict(logistic,new,type='response')
print(new); write.csv(new,'outputs/week02/fitted_probabilities.csv',row.names=FALSE)
png('outputs/week02/glm_comparison.png',width=1200,height=750,res=150)
plot(new$prev_injuries,new$observed,pch=19,ylim=c(0,.65),xlab='Previous injuries',ylab='Injury probability')
x <- data.frame(prev_injuries=seq(0,4,length.out=200))
lines(x$prev_injuries,predict(linear,x),lty=2)
lines(x$prev_injuries,predict(logistic,x,type='response'),col='steelblue',lwd=2)
legend('topleft',c('Observed proportions','Linear probability','Logistic GLM'),pch=c(19,NA,NA),lty=c(NA,2,1),col=c('black','black','steelblue'),bty='n')
dev.off()
# Do not claim observed linear predictions are invalid if they are within [0,1].
print(range(fitted(linear)))
# Count response: compare candidate mean/variance, without duplicating Q B.
print(c(mean=mean(m$goals_scored),variance=var(m$goals_scored)))
print(summary(glm(goals_scored~1,family=poisson(link='log'),data=m)))


# Supporting descriptive statistics

injury_counts <- table(
  Previous_injuries = p$prev_injuries,
  Injured = p$injured
)

injury_summary <- data.frame(
  previous_injuries = as.integer(rownames(injury_counts)),
  total_players = rowSums(injury_counts),
  injured_players = as.integer(injury_counts[, "1"])
)

injury_summary$injury_proportion <-
  injury_summary$injured_players / injury_summary$total_players

print(injury_summary)

write.csv(
  injury_summary,
  "outputs/week02/injury_summary.csv",
  row.names = FALSE
)

# Convert the estimated coefficient into an odds ratio.
print(exp(coef(logistic)["prev_injuries"]))

# Record the R environment for reproducibility.
writeLines(
  capture.output(sessionInfo()),
  "outputs/week02/session_info.txt"
)