# Shared player data and candidate baseline for Analyses 1 and 3.
read_injury_players <- function(path = "data/raw/league_players.csv") {
  d <- read.csv(path, stringsAsFactors = FALSE)
  stopifnot(nrow(d) == 620L, ncol(d) == 8L, !anyNA(d),
            all(d$injured %in% 0:1), sum(d$injured) == 115L,
            all(d$training_load %in% 1:5), all(d$prev_injuries %in% 0:4),
            all(d$age >= 17 & d$age <= 36), length(unique(d$team)) == 24L)
  d$team <- factor(d$team)
  d$position <- relevel(factor(d$position), ref = "DEF")
  d$age_band <- cut(d$age, breaks = c(-Inf, 23, 27, Inf),
                    labels = c("17-23", "24-27", "28+"))
  d$age_c <- d$age - 25
  d
}

injury_baseline <- injured ~ age_band * training_load + prev_injuries

# Linear contrasts: one load step at each age band and one prior injury.
injury_or <- function(model, covariance = vcov(model), estimates = coef(model)) {
  X <- matrix(0, nrow = 4, ncol = length(estimates),
              dimnames = list(c("Load: 17-23", "Load: 24-27", "Load: 28+",
                                "Previous injury"), names(estimates)))
  X[1:3, "training_load"] <- 1
  X[2, "age_band24-27:training_load"] <- 1
  X[3, "age_band28+:training_load"] <- 1
  X[4, "prev_injuries"] <- 1
  eta <- drop(X %*% estimates)
  se <- sqrt(diag(X %*% covariance %*% t(X)))
  data.frame(comparison = rownames(X), OR = exp(eta),
             lower = exp(eta - qnorm(.975)*se),
             upper = exp(eta + qnorm(.975)*se), row.names = NULL)
}
