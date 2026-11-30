# Load data and convert home_away to a categorical factor
matches <- read.csv("ashford_matches.csv")
matches$home_away <- factor(matches$home_away)

# Fit Poisson regression (appropriate for non-negative count data like goals)
goals_model <- glm(goals_scored ~ home_away + opponent_rank,
                   data = matches, family = poisson)
summary(goals_model)

# Standardised residuals: how far each match is from what the model predicted
res <- rstandard(goals_model)
range(res)

# Leverage: how unusual each match's inputs are (rule of thumb: above 2p/n = 2*3/46)
lev <- hatvalues(goals_model)
sum(lev > 2 * 3 / nrow(matches))

# Cook's distance: find the single most influential match and inspect it
cooks <- cooks.distance(goals_model)
which.max(cooks)
matches[which.max(cooks), ]

# Refit without match 8 to check whether it is an influential observation
goals_no8 <- glm(goals_scored ~ home_away + opponent_rank,
                 data = matches[-8, ], family = poisson)
summary(goals_no8)