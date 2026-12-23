# Analysis 3: reconciliation checks for the agreed player model.
# Keep the club-only exploration and figures in the existing Question C scripts.
source("scripts/Shared_Injury_Model.R")
players <- read_injury_players()
if (!requireNamespace("lme4", quietly = TRUE))
  stop("Install lme4 once using install.packages('lme4').")
out <- "outputs/question_C_reconciliation"
dir.create(out, recursive=TRUE, showWarnings=FALSE)
save_table <- function(d, name) write.csv(d,file.path(out,paste0(name,".csv")),row.names=FALSE)
base <- glm(injury_baseline, data=players, family=binomial(link="logit"))
fixed <- glm(update(injury_baseline,.~.+team), data=players, family=binomial(link="logit"))
random <- lme4::glmer(update(injury_baseline,.~.+(1|team)), data=players,
                      family=binomial(link="logit"),nAGQ=1)
print(anova(base,fixed,test="Chisq"))
lr_fixed <- deviance(base)-deviance(fixed)
df_fixed <- df.residual(base)-df.residual(fixed)
lr_random <- max(0,as.numeric(2*(logLik(random)-logLik(base))))
p_random <- if(lr_random < 1e-8) 1 else .5*pchisq(lr_random,1,lower.tail=FALSE)
sd_random <- as.numeric(attr(lme4::VarCorr(random)$team,"stddev"))
print(lme4::isSingular(random))
print(AIC(base,fixed,random))
ci_random <- as.numeric(confint(random,parm="theta_",method="profile"))
ash <- players$team=="Ashford United"
r <- data.frame(fixed_LR=lr_fixed,fixed_df=df_fixed,
                fixed_p=pchisq(lr_fixed,df_fixed,lower.tail=FALSE),
                random_LR=lr_random,random_p=p_random,random_SD=sd_random,
                SD_lower=ci_random[1],SD_upper=ci_random[2],
                AIC_baseline=AIC(base),AIC_fixed=AIC(fixed),AIC_random=AIC(random),
                Ashford_n=sum(ash),Ashford_observed=sum(players$injured[ash]),
                Ashford_expected=sum(fitted(base)[ash]))
print(r)
save_table(r,"adjusted_club_results")
# All three load contrasts, not just one coefficient, must be compared.
base_or <- injury_or(base); base_or$model <- "Player only"
fixed_or <- injury_or(fixed); fixed_or$model <- "Player + fixed club"
# Mixed-model coefficients/covariances refer only to fixed effects.
random_or <- injury_or(random, covariance=as.matrix(vcov(random)),
                       estimates=lme4::fixef(random))
random_or$model <- "Player + random club"
save_table(rbind(base_or,fixed_or,random_or),"player_effects_by_model")
# Sensitivity of club fixed-effect inference to alternative player model specifications.
alt <- list(additive=injured~age+training_load+prev_injuries,
            continuous=injured~age_c*training_load+prev_injuries,
            quadratic=injured~(age_c+I(age_c^2))*training_load+prev_injuries,
            banded=injury_baseline)
checks <- do.call(rbind,lapply(names(alt),function(nm) {
  m <- glm(alt[[nm]], data=players, family=binomial)
  z <- glm(update(alt[[nm]],.~.+team),data=players,family=binomial)
  stat <- deviance(m)-deviance(z); df <- df.residual(m)-df.residual(z)
  data.frame(model=nm,LR=stat,df=df,p=pchisq(stat,df,lower.tail=FALSE),
             Ashford_expected=sum(fitted(m)[ash]))
}))
print(checks)
save_table(checks,"baseline_sensitivity")
writeLines(capture.output(sessionInfo()),file.path(out,"session_info.txt"))
