#Import player data
players<- read.csv("data/raw/league_players.csv")
#Inspect data 
head(players)
str(players)
summary(players)
#check for missing values 
colSums(is.na(players))
# Convert team to a categorical variable 
players$team<- factor(players$team)
#check club levels and number of players per club 
levels(players$team)
table(players$team)
#Create a contingency table 
injury.table <-table(players$team, players$injured)
injury.table
#calculate injury proportions for each club 
injury.prop<-prop.table(injury.table, margin=1)
injury.prop
#extract injury proportions 
injury.rate<-injury.prop[,"1"]
# sort injury from lowest to highest 
sort(injury.rate)
# find the range of injury rates 
range(injury.rate)
par(mfrow=c(1,1))
par(mar=c(10,4,3,1))
barplot(sort(injury.rate),las=2,col="steelblue",ylab="Proportion injured",main="Injury proportions by club", cex.names=0.8)
abline(h=mean(players$injured),col="red",lty=2)
par(mar=c(5,4,4,2)+0.1)
#chi-squared test of independence 
injury.test <-chisq.test(injury.table,correct=FALSE)
injury.test
#expected frequencies 
injury.test$expected
#pecentage of expected frequencies below 5
mean(injury.test$expected<5)*100
#minimum expected frequency 
min(injury.test$expected)
#chi-squared test with simulated p-value 
set.seed(123)
injury.sim<-chisq.test(injury.table,simulate.p.value = TRUE, B=10000)
injury.sim
#standardised residuals for injured players
round(injury.test$stdres[,"1"],2)
#each club's contribution to the chi-squared statistic 
sort(rowSums(injury.test$residuals^2),decreasing=TRUE)
#compare mean player characteristics by injury status 
aggregate(cbind(age,training_load,prev_injuries)~injured, data=players,FUN=mean)
#calculate mean player characteristics by club 
club.chars<- aggregate(cbind(age,training_load,prev_injuries)~team,data=players,FUN=mean)
club.chars
#add injury rates to club characteristics 
club.chars$injury.rate<-as.numeric(injury.rate[as.character(club.chars$team)])
club.chars
#correlations between club characteristics and injury rates 
round(cor(club.chars[,-1]),2)
#plot club characteristics against injury rates 
par(mfrow=c(1,3))
plot(club.chars$age,club.chars$injury.rate, xlab="Mean age", ylab="Injury rate", pch=19)

plot(club.chars$training_load,club.chars$injury.rate, xlab="Mean training load", ylab="Injury rate", pch=19)
plot(club.chars$prev_injuries,club.chars$injury.rate, xlab="Mean previous injuries", ylab="Injury rate", pch=19)
par(mfrow=c(1,1))
#baseline logistic regression model 
fit.base<-glm(injured~age+training_load+prev_injuries,family=binomial(link="logit"), data=players)
summary(fit.base)
#calculate odds ratios 
exp(coef(fit.base))
#calculate 95% confidence intervals for odds ratios 
exp(confint.default(fit.base))
#logistic regression with fixed club effects 
fit.fixed<-glm(injured~age+training_load+prev_injuries+team, family=binomial(link="logit"),data=players)
summary(fit.fixed)              
#likelihood ratio test 
lambda<-fit.base$deviance-fit.fixed$deviance
lambda
1-pchisq(lambda,df=fit.base$df.residual-fit.fixed$df.residual)
anova(fit.base,fit.fixed,test="Chisq")
install.packages("lme4")
library(lme4)
#binomial mixed-effects model 
fit.random<-glmer(injured~age+training_load+prev_injuries+(1|team),family=binomial(link="logit"),data=players)
summary(fit.random)
#check for singular fit 
isSingular(fit.random)
#extract random effect variance 
VarCorr(fit.random)
#compare AIC and BIC 
AIC(fit.base,fit.fixed,fit.random)
BIC(fit.base,fit.fixed,fit.random)
#compare coefficient estimates across models 
round(cbind(coef(fit.base),coef(fit.fixed)[1:4],fixef(fit.random)),3)
#compare standard errors across models 
round(cbind(sqrt(diag(vcov(fit.base))), sqrt(diag(vcov(fit.fixed)))[1:4],sqrt(diag(vcov(fit.random)))),3)
#likelihood ratio statistic 
lambda.random<-2*(logLik(fit.random)-logLik(fit.base))
as.numeric(lambda.random)
#correct negligible negative numerical error 
lambda.random<-max(0,as.numeric(lambda.random))
#boundary adjusted p-value
p.random<- if(lambda.random==0){1}else{0.5*pchisq(lambda.random,df=1,lower.tail=FALSE)}
lambda.random 
p.random
#ordinary chi-squared p-value for comparison 
1-pchisq(lambda.random,df=1)
#extract estimated club random effects 
club.effects<-ranef(fit.random)$team
club.effects
#qq-plot of random intercepts 
qqnorm(club.effects[,1], main="QQ plot of random intercepts")
qqline(club.effects[,1])
#extract random intercept standard deviation 
club.sd<-attr(VarCorr(fit.random)$team,"stddev")
club.sd
#convert to odds ratio scale 
exp(club.sd)
#95% confidence interval for random intercept SD
confint(fit.random,parm="theta_",method="profile")
#extract fixed club effects 
club.fixed<-coef(fit.fixed)[grep("^team",names(coef(fit.fixed)))]
club.fixed
#include reference club 
club.fixed<-c(0,club.fixed)
names(club.fixed)<- levels(players$team)
#centre fixed club effects 
club.fixed<-club.fixed-mean(club.fixed)
#comapre fixed club effects and BLUPs
round(cbind(fixed=club.fixed,random=club.effects[,1]),3)
#comapre fixed and random club effects 
plot(club.fixed,club.effects[,1], xlab="Centred fixed club effects", ylab="Random club effects (BLUPs)",pch=19)
abline(h=0,lty=2)
#standardised deviance residuals 
res.dev<-rstandard(fit.base,type="deviance")
#residuals against fitted values 
plot(fitted(fit.base),res.dev,xlab="Fitted probabilities", ylab="Standardised deviance residuals",main="Residuals vs Fitted values")
abline(h=0,lty=2)
#qq-plot of standardised deviance residuals 
qqnorm(res.dev)
qqline(res.dev)
#check leverage 
hatvalues(fit.base)
mean(hatvalues(fit.base))
max(hatvalues(fit.base))
#cook's distance 
cook<-cooks.distance(fit.base)
plot(cook,type="h",xlab="Observation",ylab="Cook's distance", main="Cook's distance")
abline(h=4/nrow(players),col="red",lty=2)
#maximum cook's distance 
max(cook)
#six most infulential observations 
head(sort(cook,decreasing = TRUE))
#number exceeding the threshold 
sum(cook>4/nrow(players))
#identify the two most influential observations 
influential<- order(cook,decreasing=TRUE)[1:2]
influential
#sensitivity analysis 
fit.sensitivity<-glm(injured~age+training_load+prev_injuries, family=binomial(link="logit"), data=players[-influential,])
#compare coefficients 
round(cbind(coef(fit.base),coef(fit.sensitivity)),3)
#check linearity of the logit 
fit.nonlinear<-glm(injured~age+I(age^2)+factor(training_load)+prev_injuries+I(prev_injuries^2),family=binomial(link="logit"), data=players)
#comapre with baseline model 
anova(fit.base,fit.nonlinear,test="Chisq")
#predicted injury probabilities 
players$predicted<-fitted(fit.base)
#create ten probability groups 
players$risk.group<-cut(players$predicted, breaks=unique(quantile(players$predicted, probs=seq(0,1,0.1))),include.lowest=TRUE)
#calculate observed and predicted proportions 
calibration<-aggregate(cbind(injured,predicted)~risk.group,data=players, FUN=mean)
calibration
#calibration plot 
plot(calibration$predicted,calibration$injured,xlim=c(0,1),ylim=c(0,1), xlab="Mean predicted probability", ylab="Observed injury proportion",main="Calibration plot", pch=19)
abline(0,1,col="red", lty=2)
