# WEEK 9 - SPECIALISED MODELS: PROPORTIONAL ODDS
# Rayyan
# Question: do playing at home and the opponent's league rank affect
# whether Ashford win, draw or lose a match?

library(MASS)   # polr() - comes with R
library(nnet)   # multinom() - comes with R

# Import the matches dataset
matches <- read.csv("ashford_matches.csv")
matches$home_away <- factor(matches$home_away)   # Away is the reference

# Work out the result of each match from the goals
# It is ordinal: Loss < Draw < Win
matches$result <- ifelse(matches$goals_scored > matches$goals_conceded, "Win",
                  ifelse(matches$goals_scored == matches$goals_conceded,
                         "Draw", "Loss"))
matches$result <- factor(matches$result,
                         levels = c("Loss", "Draw", "Win"),
                         ordered = TRUE)



# EXPLORE THE DATA

table(matches$result)

# Results home vs away
res_tab <- table(matches$home_away, matches$result)
res_tab
round(prop.table(res_tab, margin = 1), 2)
# Home: 15 wins out of 23, Away: 7 wins out of 23

# Results against top, middle and bottom third of the league
# (rank 1 = best team, 24 = worst)
rank_group <- cut(matches$opponent_rank, breaks = c(0, 8, 16, 24),
                  labels = c("Top 8", "Middle 8", "Bottom 8"))
table(rank_group, matches$result)

# Bar charts of the results
par(mfrow = c(1, 2))
barplot(t(prop.table(res_tab, margin = 1)),
        main = "Results home and away", cex.main = 0.9,
        ylab = "Proportion of matches",
        col = c("salmon", "grey", "lightgreen"))
legend("topright", legend = c("Win", "Draw", "Loss"),
       fill = c("lightgreen", "grey", "salmon"), cex = 0.7, bg = "white")
barplot(t(prop.table(table(rank_group, matches$result), margin = 1)),
        main = "Results by opponent rank", cex.main = 0.9,
        ylab = "Proportion of matches", cex.names = 0.8,
        col = c("salmon", "grey", "lightgreen"))
par(mfrow = c(1, 1))



# FIT THE PROPORTIONAL ODDS MODEL

# Model: logit P(result <= j) = cut point j - (b1 * home + b2 * opponent_rank)
# so a positive coefficient pushes the result towards a win
po_fit <- polr(result ~ home_away + opponent_rank,
               data = matches, Hess = TRUE)
summary(po_fit)
# Coefficients: home 1.66, opponent_rank 0.118
# Cut points: Loss|Draw 1.18, Draw|Win 2.49



# MODEL SELECTION

po_null <- polr(result ~ 1, data = matches, Hess = TRUE)
po_home <- polr(result ~ home_away, data = matches, Hess = TRUE)
po_rank <- polr(result ~ opponent_rank, data = matches, Hess = TRUE)
po_int  <- polr(result ~ home_away * opponent_rank, data = matches, Hess = TRUE)

# Do we need home/away? (compare with rank only)
anova(po_rank, po_fit)   # LRT = 7.63 on 1 df, p = 0.006, keep it

# Do we need opponent rank? (compare with home/away only)
anova(po_home, po_fit)   # LRT = 6.94 on 1 df, p = 0.008, keep it

# Do we need an interaction?
anova(po_fit, po_int)    # LRT = 0.28 on 1 df, p = 0.60, no

AIC(po_null, po_home, po_rank, po_fit, po_int)
# po_fit (home + rank) has the lowest AIC (90.9)



# CHECK THE PROPORTIONAL ODDS ASSUMPTION

# Compare with a multinomial model that ignores the ordering
mn_fit <- multinom(result ~ home_away + opponent_rank, data = matches)
AIC(mn_fit, po_fit)
# Multinomial AIC 93.1 vs proportional odds 90.9, and it needs
# 6 parameters instead of 4, so the simpler model is preferred

# Differences in logits of the cumulative probabilities (as in the notes)
mn_pr  <- predict(mn_fit, type = "probs")
mn_cpr <- apply(mn_pr, 1, cumsum)
logit <- function(x) log(x / (1 - x))
diffs <- logit(mn_cpr[2, ]) - logit(mn_cpr[1, ])
summary(diffs)
# The differences stay in a fairly narrow range (middle half 0.98 to 1.85),
# so the proportional odds assumption looks reasonable for only 46 matches



# FIT: OBSERVED VS FITTED

fitted_pr <- predict(po_fit, type = "probs")

# Expected number of losses, draws and wins, home and away
round(rowsum(fitted_pr, matches$home_away), 1)
res_tab
# Fitted counts are very close to the observed ones



# INTERPRETATION

# Odds ratios with 95% confidence intervals
b  <- coef(po_fit)
se <- sqrt(diag(vcov(po_fit)))[names(b)]
round(exp(cbind(OR = b, lower = b - 1.96 * se, upper = b + 1.96 * se)), 2)
# Home: odds of a better result are about 5.3 times higher at home
#       than away (95% CI 1.5 to 17.9)
# Opponent rank: each place lower down the league the opponent is,
#       the odds of a better result go up by about 12% (95% CI 3% to 23%)

# Same for a 5-place difference in opponent rank
round(exp(5 * c(OR = b[2], lower = b[2] - 1.96 * se[2],
                upper = b[2] + 1.96 * se[2])), 2)
# About 1.8 times the odds (95% CI 1.1 to 2.9)


# Predicted probabilities against a top, middle and bottom team
new_matches <- expand.grid(home_away = c("Away", "Home"),
                           opponent_rank = c(1, 12, 24))
cbind(new_matches, round(predict(po_fit, new_matches, type = "probs"), 2))
# e.g. away to the top team: 74% chance of losing
#      at home to the bottom team: 88% chance of winning


# Plot the predicted chance of winning against opponent rank
rank_seq <- 1:24
p_win_home <- predict(po_fit, data.frame(home_away = "Home",
                                         opponent_rank = rank_seq),
                      type = "probs")[, "Win"]
p_win_away <- predict(po_fit, data.frame(home_away = "Away",
                                         opponent_rank = rank_seq),
                      type = "probs")[, "Win"]
plot(rank_seq, p_win_home, type = "l", lwd = 2, col = "blue",
     ylim = c(0, 1),
     main = "Predicted chance of winning", cex.main = 0.9,
     xlab = "Opponent rank (1 = best team)",
     ylab = "Probability of a win")
lines(rank_seq, p_win_away, lwd = 2, col = "red", lty = 2)
legend("topleft", legend = c("Home", "Away"),
       col = c("blue", "red"), lty = c(1, 2), lwd = 2, cex = 0.8)
