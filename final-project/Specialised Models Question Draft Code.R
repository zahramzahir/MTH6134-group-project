# MTH6134 Statistical Modelling II - Group Project
# Question: do playing at home and the opponent's league rank affect whether
# Ashford win, draw or lose a match?
# Specialised model: proportional odds (ordinal logistic) regression, Week 9.
# Pair: Rayyan and Zafir. Model fitting and selection follow Rayyan's
# code/specialised_models.R; Sections 5-7 (assumption check, goodness of fit,
# residuals and influence) are the diagnostics part. [EDIT: check this
# matches who actually wrote what]
# Packages: MASS and nnet, both come with R.

library(MASS)   # polr()
library(nnet)   # multinom()

# ---- Read and prepare data ----
# Select ashford_matches.csv when prompted (or put it in the working folder).
if (interactive()) {
  matches <- read.csv(file.choose())
} else {
  matches <- read.csv("ashford_matches.csv")
}
matches$home_away <- factor(matches$home_away)       # Away is the reference

# The response is the match result, worked out from the goals.
# It is ordinal: Loss < Draw < Win.
matches$result <- ifelse(matches$goals_scored > matches$goals_conceded, "Win",
                  ifelse(matches$goals_scored == matches$goals_conceded,
                         "Draw", "Loss"))
matches$result <- factor(matches$result, levels = c("Loss", "Draw", "Win"),
                         ordered = TRUE)

# ---- Exploratory analysis ----
print(table(matches$result))
print(table(matches$home_away, matches$result))
print(round(prop.table(table(matches$home_away, matches$result), 1), 2))
rank_group <- cut(matches$opponent_rank, breaks = c(0, 8, 16, 24),
                  labels = c("Top 8", "Middle 8", "Bottom 8"))
print(table(rank_group, matches$result))

# ---- Proportional odds models ----
# Model: logit P(result <= j) = cut point j - (b1 * home + b2 * opponent_rank)
# A positive coefficient pushes the result towards a win.
po_null <- polr(result ~ 1, data = matches, Hess = TRUE)
po_home <- polr(result ~ home_away, data = matches, Hess = TRUE)
po_rank <- polr(result ~ opponent_rank, data = matches, Hess = TRUE)
po_fit  <- polr(result ~ home_away + opponent_rank, data = matches, Hess = TRUE)
po_int  <- polr(result ~ home_away * opponent_rank, data = matches, Hess = TRUE)
print(summary(po_fit))

# ---- Model selection ----
# Likelihood ratio tests. H0: the extra term has coefficient 0.
print(anova(po_rank, po_fit))   # do we need home_away?
print(anova(po_home, po_fit))   # do we need opponent_rank?
print(anova(po_fit, po_int))    # do we need the interaction?
print(AIC(po_null, po_home, po_rank, po_fit, po_int))
# Provisional model: home_away + opponent_rank (lowest AIC)

# ---- Proportional odds assumption ----
# (a) Compare with a multinomial model that ignores the ordering.
mn_fit <- multinom(result ~ home_away + opponent_rank, data = matches,
                   trace = FALSE)
df_diff <- mn_fit$edf - (length(coef(po_fit)) + length(po_fit$zeta))
cat("LRT polr vs multinom: stat =", deviance(po_fit) - deviance(mn_fit),
    " df =", df_diff, " p =",
    pchisq(deviance(po_fit) - deviance(mn_fit), df_diff, lower.tail = FALSE), "\n")
print(AIC(po_fit, mn_fit))
# (b) Slopes from the two cumulative binary logistic models should be similar.
matches$not_loss <- as.integer(matches$result != "Loss")
matches$is_win   <- as.integer(matches$result == "Win")
fit_nl <- glm(not_loss ~ home_away + opponent_rank, data = matches, family = binomial)
fit_w  <- glm(is_win   ~ home_away + opponent_rank, data = matches, family = binomial)
print(round(cbind(not_loss = coef(fit_nl)[-1], win = coef(fit_w)[-1],
                  ordinal = coef(po_fit)), 3))

# ---- Goodness of fit: observed against fitted counts ----
pr <- predict(po_fit, type = "probs")
observed <- table(matches$home_away, matches$result)
expected <- rowsum(pr, matches$home_away)
print(observed)
print(round(expected, 1))
obs_r <- table(rank_group, matches$result)
exp_r <- rowsum(pr, rank_group)
print(obs_r)
print(round(exp_r, 1))
# The fitted counts are very close to the observed counts at each venue, and
# reasonably close across the rank groups. With only 46 matches the expected
# counts are small, so this is a visual check and not a formal test.

# ---- Residuals and influential matches ----
# Probability the model gave to the result that actually happened.
# Low values mean a surprising result (the ordinal version of an outlier).
p_obs <- pr[cbind(1:nrow(matches), as.integer(matches$result))]
surprise <- order(p_obs)[1:5]
print(cbind(matches[surprise, c("home_away", "opponent_rank", "goals_scored",
                                "goals_conceded", "result")],
            p_obs = round(p_obs[surprise], 3)))

# Influence: refit leaving out each match in turn and see how far the two
# coefficients move (the same idea as Cook's distance, done by refitting).
n <- nrow(matches)
loo <- t(sapply(1:n, function(i) {
  f <- tryCatch(polr(result ~ home_away + opponent_rank, data = matches[-i, ],
                     Hess = TRUE), error = function(e) NULL)
  if (is.null(f)) c(NA, NA) else coef(f)
}))
colnames(loo) <- names(coef(po_fit))
change <- sweep(loo, 2, coef(po_fit))
se_full <- sqrt(diag(vcov(po_fit)))[names(coef(po_fit))]
std_change <- sweep(change, 2, se_full, "/")       # change in units of std. errors
colnames(std_change) <- c("home_change", "rank_change")
top <- order(apply(abs(std_change), 1, max), decreasing = TRUE)[1:5]
print(cbind(matches[top, c("home_away", "opponent_rank", "result")],
            round(std_change[top, ], 2)))

par(mfrow = c(1, 2))
plot(std_change[, 1], type = "h", xlab = "Match left out",
     ylab = "Change in home coefficient (std. errors)")
abline(h = 0)
plot(std_change[, 2], type = "h", xlab = "Match left out",
     ylab = "Change in opponent_rank coefficient (std. errors)")
abline(h = 0)
par(mfrow = c(1, 1))

# Sensitivity: refit without the most influential match (a check, not a decision
# to remove it)
worst <- top[1]
po_sens <- update(po_fit, data = matches[-worst, ], Hess = TRUE)
print(round(cbind(full = coef(po_fit), without_match = coef(po_sens)), 3))

# ---- Odds ratios and 95% confidence intervals ----
b  <- coef(po_fit)
se <- sqrt(diag(vcov(po_fit)))[names(b)]
print(round(exp(cbind(OR = b, lower = b - 1.96 * se, upper = b + 1.96 * se)), 2))
# Opponent rank for a 5-place difference
print(round(exp(5 * c(OR = b[2], lower = b[2] - 1.96 * se[2],
                      upper = b[2] + 1.96 * se[2])), 2))

# ---- Predicted probabilities ----
new_matches <- expand.grid(home_away = c("Away", "Home"),
                           opponent_rank = c(1, 12, 24))
print(cbind(new_matches, round(predict(po_fit, new_matches, type = "probs"), 2)))

rank_seq <- 1:24
p_win <- function(loc) predict(po_fit, data.frame(home_away = loc,
                               opponent_rank = rank_seq), type = "probs")[, "Win"]
plot(rank_seq, p_win("Home"), type = "l", lwd = 2, col = "blue", ylim = c(0, 1),
     xlab = "Opponent rank (1 = best team)", ylab = "Probability of a win",
     main = "Predicted chance of winning")
lines(rank_seq, p_win("Away"), lwd = 2, col = "red", lty = 2)
legend("topleft", legend = c("Home", "Away"), col = c("blue", "red"),
       lty = c(1, 2), lwd = 2, bty = "n")
