# ============================================================
# MTH6134 - Statistical Modelling II
# Question A - Player Injuries in the Midland Premier League
# Group member: Hussain
# Date: 3-4 December 2026
#
# Research question:
# Which player characteristics are associated with whether
# a player experiences an injury during the season?
#
# Methods:
# 1. Exploratory data analysis
# 2. Binomial logistic regression
# 3. Likelihood ratio tests and model selection
# 4. Residual and influence diagnostics
# 5. Odds ratios and confidence intervals
# 6. Predicted injury probabilities
#
# Data: Midland Premier League 2023/24
# Dependencies: Base R; sandwich package optional
# ============================================================
p <- read.csv('data/raw/league_players.csv')
stopifnot(nrow(p)==620,ncol(p)==8,!anyNA(p),all(p$injured %in% 0:1),all(p$training_load %in% 1:5),all(p$prev_injuries >=0),length(unique(p$team))==24)
p$position <- relevel(factor(p$position),ref='DEF'); p$team <- factor(p$team)
out <- 'outputs/question_A'; dir.create(out,recursive=TRUE,showWarnings=FALSE)
write <- function(x,n,row.names=FALSE) write.csv(x,file.path(out,paste0(n,'.csv')),row.names=row.names)
print(summary(p)); print(colSums(is.na(p))); print(sum(p$injured))
rate <- function(v) { t <- table(v,p$injured); data.frame(level=rownames(t),n=rowSums(t),injured=t[,'1'],proportion=t[,'1']/rowSums(t)) }
for(v in c('position','training_load','prev_injuries')) write(rate(p[[v]]),paste0('injury_by_',v))
write(aggregate(injured~training_load+prev_injuries,p,function(x)c(n=length(x),injured=sum(x),proportion=mean(x))),'joint_injury_rates')
write(aggregate(cbind(age,minutes_played,bmi,training_load,prev_injuries)~injured,p,mean),'numeric_means_by_injury')
write(cor(p[c('age','minutes_played','bmi','training_load','prev_injuries')]),'predictor_correlations',TRUE)
fit <- function(form,data=p) glm(as.formula(paste('injured ~',form)),family=binomial(link='logit'),data=data)
core <- 'age+training_load+prev_injuries'; b <- fit(core); full <- fit(paste(core,'+position+bmi+minutes_played'))
stopifnot(b$converged,full$converged,!anyNA(coef(b)))
compare <- function(label,small,big){ a <- fit(small); z <- fit(big); lr <- a$deviance-z$deviance; df <- a$df.residual-z$df.residual; data.frame(comparison=label,reduced=small,larger=big,LR=lr,df=df,p=pchisq(lr,df,lower.tail=FALSE),AIC_reduced=AIC(a),AIC_larger=AIC(z)) }
res <- rbind(compare('Overall','1',core),compare('Extra predictors jointly',core,paste(core,'+position+bmi+minutes_played')),compare('Age','training_load+prev_injuries',core),compare('Training load','age+prev_injuries',core),compare('Previous injuries','age+training_load',core),compare('Training load as factor',core,'age+factor(training_load)+prev_injuries'),compare('Previous injuries as factor',core,'age+training_load+factor(prev_injuries)'),compare('Age curvature',core,paste(core,'+I(age^2)')),compare('Age x previous injuries',core,paste(core,'+age:prev_injuries')),compare('Position',core,paste(core,'+position')),compare('BMI',core,paste(core,'+bmi')),compare('Minutes',core,paste(core,'+minutes_played')))
print(res); write(res,'model_comparisons')
ratios <- function(model) { s <- coef(summary(model)); ci <- confint.default(model); data.frame(coefficient=s[,1],SE=s[,2],p_Wald=s[,4],ratio=exp(s[,1]),lower_95=exp(ci[,1]),upper_95=exp(ci[,2])) }
print(summary(b)); write(ratios(b),'final_odds_ratios',TRUE); write(ratios(full),'full_model',TRUE)
new <- data.frame(age=c(21,31),training_load=c(1,5),prev_injuries=c(0,3))
z <- predict(b,new,type='link',se.fit=TRUE)
write(cbind(new,mean=plogis(z$fit),lower_95=plogis(z$fit-1.96*z$se.fit),upper_95=plogis(z$fit+1.96*z$se.fit)),'example_predictions')
# Individual Bernoulli data: do not use pchisq(residual deviance,df) as an overall GOF test.
h <- hatvalues(b); cook <- cooks.distance(b); std <- rstandard(b,type='deviance'); ph <- fitted(b)
write(data.frame(row=seq_len(nrow(p)),fitted=ph,pearson=residuals(b,type='pearson'),deviance=residuals(b,type='deviance'),std_deviance=std,leverage=h,cooks_distance=cook),'diagnostics')
idx <- order(cook,decreasing=TRUE)[1:2]; print(idx); print(p[idx,]); print(c(max_cook=max(cook),max_leverage=max(h),Brier=mean((p$injured-ph)^2)))
write(ratios(fit(core,p[-idx,])),'sensitivity_drop_top2',TRUE)
# Ties in fitted risk are kept together; within-sample calibration, not external validation.
grp <- cut(ph,breaks=unique(quantile(ph,seq(0,1,.1))),include.lowest=TRUE)
cal <- aggregate(cbind(observed=p$injured,predicted=ph)~grp,FUN=mean); cal$n <- as.numeric(table(grp)); write(cal,'calibration')
png(file.path(out,'injury_proportions.png'),width=1650,height=600,res=150); par(mfrow=c(1,3),mar=c(4,4,2,1))
for(v in c('position','training_load','prev_injuries')) {t <- rate(p[[v]]); z <- 1.96; phat <- t$proportion; den <- 1+z^2/t$n; ctr <- (phat+z^2/(2*t$n))/den; half <- z*sqrt(phat*(1-phat)/t$n+z^2/(4*t$n^2))/den; plot(seq_len(nrow(t)),phat,pch=19,xaxt='n',ylim=c(0,.7),xlab=v,ylab='Injury proportion');axis(1,at=seq_len(nrow(t)),labels=t$level);segments(seq_len(nrow(t)),ctr-half,seq_len(nrow(t)),ctr+half);abline(h=mean(p$injured),lty=2)};dev.off()
png(file.path(out,'diagnostic_panel.png'),width=1350,height=1050,res=150);par(mfrow=c(2,2));plot(ph,std,pch=16,cex=.55,xlab='Fitted probability',ylab='Standardised deviance residual');abline(h=0,lty=2);plot(ph,residuals(b,type='pearson'),pch=16,cex=.55,xlab='Fitted probability',ylab='Pearson residual');abline(h=0,lty=2);plot(cook,type='h',xlab='Row',ylab="Cook's distance");abline(h=8/(nrow(p)-2*length(coef(b))),lty=2);plot(cal$predicted,cal$observed,xlim=c(0,.6),ylim=c(0,.6),pch=19,xlab='Mean predicted',ylab='Observed proportion');abline(0,1,lty=2);dev.off()
# Optional QQ plot: binary residuals are not expected to be normal.
png(file.path(out,'qq_residuals.png'),width=750,height=750,res=120);qqnorm(std);qqline(std);dev.off()
# Club dependence: leave mixed effects to Question C. Optional cluster sandwich SE.
if(requireNamespace('sandwich',quietly=TRUE)) {se <- sqrt(diag(sandwich::vcovCL(b,cluster=p$team,type='HC1')));write(data.frame(term=names(coef(b)),estimate=coef(b),cluster_SE=se),'cluster_SE_optional')}
print(sessionInfo())

# ============================================================
# Additional diagnostic summaries and reproducibility
# ============================================================

n <- nobs(b)
k <- length(coef(b))

leverage_threshold <- 2 * k / n
cook_threshold <- 8 / (n - 2 * k)

diagnostic_summary <- data.frame(
  observations = n,
  parameters = k,
  residual_deviance = deviance(b),
  residual_df = df.residual(b),
  AIC = AIC(b),
  max_leverage = max(h),
  leverage_threshold = leverage_threshold,
  high_leverage_count = sum(h > leverage_threshold),
  max_cooks_distance = max(cook),
  cooks_threshold = cook_threshold,
  influential_count = sum(cook > cook_threshold),
  Brier_score = mean((p$injured - fitted(b))^2),
  null_Brier_score = mean(
    (p$injured - mean(p$injured))^2
  )
)

print(diagnostic_summary)

write(
  diagnostic_summary,
  "diagnostic_summary"
)

# Identify observations flagged by either screening rule.

flagged <- which(
  h > leverage_threshold |
    cook > cook_threshold
)

influence_summary <- data.frame(
  row = flagged,
  p[flagged, ],
  fitted_probability = fitted(b)[flagged],
  leverage = h[flagged],
  cooks_distance = cook[flagged]
)

write(influence_summary, "flagged_observations")

# Dedicated leverage and influence plots.

png(
  file.path(out, "influence_diagnostics.png"),
  width = 1400,
  height = 700,
  res = 150
)

par(mfrow = c(1, 2))

plot(
  h,
  type = "h",
  xlab = "Observation",
  ylab = "Leverage",
  main = "Leverage diagnostics"
)

abline(
  h = leverage_threshold,
  col = "steelblue",
  lty = 2
)

plot(
  cook,
  type = "h",
  xlab = "Observation",
  ylab = "Cook's distance",
  main = "Influence diagnostics"
)

abline(
  h = cook_threshold,
  col = "steelblue",
  lty = 2
)

text(
  idx,
  cook[idx],
  labels = idx,
  pos = 3,
  cex = 0.75
)

dev.off()

# Export model output and R environment.

writeLines(
  capture.output(summary(b)),
  file.path(out, "final_model_summary.txt")
)

writeLines(
  capture.output(sessionInfo()),
  file.path(out, "session_info.txt")
)

# Verify that the fitted model satisfies basic numerical checks.

stopifnot(
  b$converged,
  all(is.finite(coef(b))),
  all(fitted(b) > 0),
  all(fitted(b) < 1),
  nobs(b) == 620
)

