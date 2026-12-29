# Analysis 1: player characteristics and injury.
# Run from the shared RStudio project root. The additive investigation is preserved.
source("scripts/Shared_Injury_Model.R")
players <- read_injury_players()
out <- "outputs/question_A_revision"
dir.create(out, recursive = TRUE, showWarnings = FALSE)
save_table <- function(d, name) write.csv(d, file.path(out, paste0(name, ".csv")),
                                          row.names = FALSE)
fit <- function(f, d = players) {
  m <- glm(f, data = d, family = binomial(link = "logit"))
  stopifnot(m$converged, all(is.finite(coef(m))))
  m
}
lr <- function(label, small, large) {
  stopifnot(nobs(small) == nobs(large), df.residual(small) > df.residual(large))
  test <- deviance(small) - deviance(large)
  df <- df.residual(small) - df.residual(large)
  data.frame(comparison = label, LR = test, df = df, p = pchisq(test, df, lower.tail = FALSE))
}
wilson <- function(k, n) {
  z <- qnorm(.975)
  prop <- k/n
  den <- 1 + z^2/n
  mid <- (prop + z^2/(2*n))/den
  half <- z * sqrt(prop*(1-prop)/n + z^2/(4*n^2))/den
  data.frame(lower = pmax(0, mid-half), upper = pmin(1, mid+half))
}
rate <- function(variable) {
  tab <- table(variable, players$injured)
  n <- rowSums(tab)
  k <- tab[,"1"]
  data.frame(level = rownames(tab), n = n, injured = k, observed = k/n,
             wilson(k,n), row.names = NULL)
}
for (v in c("position", "training_load", "prev_injuries", "age_band"))
  save_table(rate(players[[v]]), paste0("injury_by_", v))
print(summary(players))
print(table(players$age_band, players$training_load))
save_table(aggregate(cbind(age, bmi, minutes_played, training_load, prev_injuries)
                     ~ injured, data = players, mean), "numeric_means")
cor_vars <- c("age", "bmi", "minutes_played", "training_load", "prev_injuries")
write.csv(cor(players[cor_vars]), file.path(out, "predictor_correlations.csv"))

# Original additive model and hierarchical interaction alternatives.
m0 <- fit(injured ~ 1)
m_add <- fit(injured ~ age + training_load + prev_injuries)
m_full <- fit(injured ~ age + training_load + prev_injuries + position + bmi + minutes_played)
m_cont <- fit(injured ~ age_c * training_load + prev_injuries)
m_band_add <- fit(injured ~ age_band + training_load + prev_injuries)
m_band <- fit(injury_baseline)
m_quad <- fit(injured ~ (age_c + I(age_c^2)) * training_load + prev_injuries)
tests <- rbind(
  lr("Overall additive model", m0, m_add),
  lr("Additional player predictors (additive)", m_add, m_full),
  lr("Age (additive)", fit(injured ~ training_load + prev_injuries), m_add),
  lr("Load (additive)", fit(injured ~ age + prev_injuries), m_add),
  lr("Prior injury (additive)", fit(injured ~ age + training_load), m_add),
  lr("Load as factor (additive)", m_add, fit(injured ~ age + factor(training_load) + prev_injuries)),
  lr("Prior injury as factor (additive)", m_add, fit(injured ~ age + training_load + factor(prev_injuries))),
  lr("Quadratic age (additive)", m_add, fit(injured ~ age + I(age^2) + training_load + prev_injuries)),
  lr("Continuous age by load", m_add, m_cont),
  lr("Age by previous injury", m_add, fit(injured ~ age + training_load + prev_injuries + age:prev_injuries)),
  lr("Load by previous injury", m_add, fit(injured ~ age + training_load + prev_injuries + training_load:prev_injuries)),
  lr("Age band by load", m_band_add, m_band),
  lr("Quadratic age and load interaction", m_cont, m_quad),
  lr("Load as factor within bands", m_band, fit(injured ~ age_band * factor(training_load) + prev_injuries)),
  lr("Prior injury as factor", m_band, fit(injured ~ age_band * training_load + factor(prev_injuries))),
  lr("Band by prior injury", m_band, fit(injured ~ age_band * training_load + prev_injuries + age_band:prev_injuries)),
  lr("Load by prior injury in banded model", m_band, fit(injured ~ age_band * training_load + prev_injuries + training_load:prev_injuries)),
  lr("Additional player predictors (banded)", m_band, fit(injured ~ age_band * training_load + prev_injuries + position + bmi + minutes_played)),
  lr("Continuous age within bands", m_band, fit(injured ~ age_band * training_load + prev_injuries + age_c))
)
print(tests)
save_table(tests, "nested_model_tests")

# Grouped calibration: approximate descriptive check; tied predictions kept together.
calibration <- function(model) {
  ph <- fitted(model)
  y <- model.response(model.frame(model))
  group <- cut(ph, unique(quantile(ph, probs = seq(0,1,.1))), include.lowest = TRUE)
  tab <- aggregate(cbind(observed = y, predicted = ph) ~ group, FUN = mean)
  tab$n <- as.integer(table(group)[as.character(tab$group)])
  tab$expected <- tab$n * tab$predicted
  tab$injured <- round(tab$n * tab$observed)
  tab
}
hl <- function(model) {
  tab <- calibration(model)
  stat <- sum((tab$injured - tab$expected)^2 /
              (tab$expected*(1-tab$expected/tab$n)))
  df <- nrow(tab)-2
  c(HL = stat, HL_df = df, HL_p = pchisq(stat, df, lower.tail = FALSE))
}
models <- list(additive=m_add, continuous_interaction=m_cont,
               band_additive=m_band_add, band_interaction=m_band, quadratic_interaction=m_quad)
comparison <- do.call(rbind, lapply(names(models), function(name) {
  m <- models[[name]]
  data.frame(model = name, parameters = length(coef(m)), AIC = AIC(m),
             Brier = mean((players$injured-fitted(m))^2),
             as.list(hl(m)))
}))

# Supplementary leave-one-club-out cross-validation.
# Used to compare predictive performance, not to select
# the final model automatically.

club_cv <- function(formula) {
  ph <- rep(NA_real_, nrow(players))
  
  for (club in levels(players$team)) {
    hold <- players$team == club
    train <- fit(formula, players[!hold, ])
    ph[hold] <- predict(
      train, players[hold, ],
      type = "response"
    )
  }
  
  stopifnot(all(is.finite(ph)))
  
  safe <- pmin(pmax(ph, 1e-12), 1 - 1e-12)
  
  c(
    CV_Brier = mean((players$injured - ph)^2),
    CV_logloss = -mean(
      players$injured * log(safe) +
        (1 - players$injured) * log1p(-safe)
    )
  )
}

cv_results <- t(vapply(
  models,
  function(m) club_cv(formula(m)),
  numeric(2)
))

comparison$CV_Brier <- cv_results[comparison$model, "CV_Brier"]
comparison$CV_logloss <- cv_results[comparison$model, "CV_logloss"]

print(comparison)
save_table(comparison, "candidate_models")

# Banded model is the shared candidate: compare alternatives above before group agreement.
fit_final <- m_band
cal <- calibration(fit_final)
save_table(cal, "calibration")
pfit <- fitted(fit_final)
n <- nobs(fit_final)
k <- length(coef(fit_final))
h <- hatvalues(fit_final)
cook <- cooks.distance(fit_final)
rp <- rstandard(fit_final, type = "pearson")
rd <- rstandard(fit_final, type = "deviance")
hlim <- 2*k/n
clim <- 8/(n-2*k)
diagnostics <- data.frame(row = seq_len(n), fitted = pfit, std_pearson = rp,
                          std_deviance = rd, leverage = h, cook = cook)
save_table(diagnostics, "diagnostics")
save_table(cbind(players, diagnostics)[h > hlim | cook > clim, ], "flagged_observations")
idx <- which(cook > clim)
stopifnot(length(idx) == 13L)
save_table(cbind(players, diagnostics)[idx, ], "cook_flagged_rows")
summary_d <- data.frame(n = n, parameters = k, max_leverage = max(h),
                        leverage_cutoff = hlim, high_leverage = sum(h>hlim),
                        max_Cook = max(cook), Cook_cutoff = clim, Cook_flagged = sum(cook>clim),
                        std_Pearson_gt3 = sum(abs(rp)>3), std_deviance_gt3 = sum(abs(rd)>3))
print(summary_d)
save_table(summary_d, "diagnostic_summary")
# Refit without all 13 Cook's-distance flags, not just the two largest.
# Do not remove these players from the final full-data fit.
sensitivity <- fit(injury_baseline, players[-idx, ])
stopifnot(nobs(sensitivity) == n - length(idx))
sensitivity_or <- injury_or(sensitivity)
full_or <- injury_or(fit_final)
save_table(sensitivity_or, "sensitivity_drop_all13")
sensitivity_comparison <- data.frame(
  comparison = full_or$comparison,
  full_OR = full_or$OR,
  excluding_all13_OR = sensitivity_or$OR,
  sensitivity_lower = sensitivity_or$lower,
  sensitivity_upper = sensitivity_or$upper
)
print(sensitivity_comparison)
save_table(sensitivity_comparison, "sensitivity_comparison_all13")
save_table(diagnostics[abs(rp)>3, ], "large_pearson_residuals")

# Odds ratios are calculated via contrasts, including covariance of coefficients.
ors <- injury_or(fit_final)
ci_profile <- exp(confint(fit_final, parm = "prev_injuries"))
print(ci_profile)
ors[4, c("lower","upper")] <- as.numeric(ci_profile)
print(ors)
save_table(ors, "odds_ratios")
if (requireNamespace("sandwich", quietly = TRUE)) {
  robust <- sandwich::vcovCL(fit_final, cluster = players$team, type = "HC1")
  save_table(injury_or(fit_final, covariance = robust), "cluster_robust_optional")
}

# Both reported profiles occur in the age-band data; use link-scale mean-risk CIs.
profiles <- data.frame(age_band = factor(c("17-23","28+"), levels = levels(players$age_band)),
                       training_load = c(1,5), prev_injuries = c(0,2))
pr <- predict(fit_final, profiles, type = "link", se.fit = TRUE)
profiles$matching_players <- vapply(seq_len(nrow(profiles)), function(i) {
  sum(players$age_band == profiles$age_band[i] &
      players$training_load == profiles$training_load[i] &
      players$prev_injuries == profiles$prev_injuries[i])
}, integer(1))
profiles$estimate <- plogis(pr$fit)
profiles$lower <- plogis(pr$fit-qnorm(.975)*pr$se.fit)
profiles$upper <- plogis(pr$fit+qnorm(.975)*pr$se.fit)
print(profiles)
save_table(profiles, "example_probabilities")

# Compare observed and fitted proportions for the same players, not an artificial prior-injury profile.
tmp <- transform(players, fitted_band = pfit, fitted_cont = fitted(m_cont))
cells <- aggregate(cbind(injured, fitted_band, fitted_cont) ~ age_band + training_load,
                   data = tmp, FUN = mean)
cells$n <- as.integer(mapply(function(a,l) sum(players$age_band == a & players$training_load == l),
                              as.character(cells$age_band), cells$training_load))
cells <- cbind(cells, wilson(round(cells$injured*cells$n),cells$n))
save_table(cells, "age_load_cells")
old_hist <- rate(players$prev_injuries)
png(file.path(out, "injury_figure.png"), width = 1800, height = 780, res = 190)
par(mfrow = c(1,2), mar = c(4,4,1.5,.8), mgp = c(2.4,.7,0))
cols <- c("#28649B","#A46515","#9D2C47")
plot(NA, xlim=c(.8,5.2), ylim=c(0,1), xlab="Training load", ylab="Injury proportion",
     xaxt="n", main="(a) Age and training")
axis(1,at=1:5)
for (i in seq_along(levels(players$age_band))) {
  d <- cells[cells$age_band == levels(players$age_band)[i], ]
  d <- d[order(d$training_load), ]
  x <- d$training_load + (i-2)*.08
  segments(x,d$lower,x,d$upper,col=cols[i])
  points(x,d$injured,pch=c(16,17,15)[i],col=cols[i])
  lines(x,d$fitted_band,lty=i,col=cols[i],lwd=2)
}
legend("topleft",legend=levels(players$age_band),pch=c(16,17,15),lty=1:3,col=cols,bty="n",cex=.85)
plot(cal$predicted,cal$observed,pch=19,xlim=c(0,.65),ylim=c(0,.65),
     xlab="Mean fitted injury probability",ylab="Observed injury proportion",
     main="(b) Grouped calibration")
abline(0,1,lty=2)
dev.off()
png(file.path(out, "previous_injury_figure.png"),width=1000,height=700,res=150)
plot(as.numeric(old_hist$level),old_hist$observed,pch=19,ylim=c(0,.75),xlab="Previous injuries",ylab="Injury proportion")
segments(as.numeric(old_hist$level),old_hist$lower,as.numeric(old_hist$level),old_hist$upper)
abline(h=mean(players$injured),lty=2)
dev.off()
png(file.path(out, "diagnostics_figure.png"),width=1400,height=1000,res=150)
par(mfrow=c(2,2))
plot(pfit,rd,pch=16,cex=.5,xlab="Fitted probability",ylab="Standardised deviance residual")
abline(h=0,lty=2)
plot(pfit,rp,pch=16,cex=.5,xlab="Fitted probability",ylab="Standardised Pearson residual")
abline(h=c(-3,0,3),lty=2)
plot(h,type="h",xlab="Row",ylab="Leverage"); abline(h=hlim,lty=2)
plot(cook,type="h",xlab="Row",ylab="Cook's distance"); abline(h=clim,lty=2)
dev.off()
writeLines(capture.output(summary(fit_final)), file.path(out,"final_model_summary.txt"))
writeLines(capture.output(sessionInfo()), file.path(out,"session_info.txt"))
stopifnot(nobs(fit_final)==620, all(pfit>0 & pfit<1))
