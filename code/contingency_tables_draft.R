matches <- read.csv("ashford_matches.csv")
players <- read.csv("league_players.csv")

# The log-linear model: Are position, injury and training load associated with eachother?

# Select the players dataset with variables: position, injured, training_load and convert into factors
players$position <- factor(players$position,
                           levels = c("GK", "DEF", "MID", "FWD"))
players$injured <- factor(players$injured, 
                          levels = c(0, 1), labels = c("No", "Yes"))
players$prev_injuries <- factor(players$prev_injuries,
                                levels = c("0", "1", "2", "3", "4"))
players$training_load <- factor(players$training_load,
                                levels = c("1", "2", "3", "4", "5"))

# Convert data into the familiar format (frequency)
injury_counts <- as.data.frame(xtabs(~ position + injured + training_load, data = players))

# Case 1: fit the saturated model (full model), a log-linear model
sat_glm <- glm(Freq ~ position * injured * training_load, family = poisson, data = injury_counts)
summary(sat_glm)

# Check if the 3-way interaction is significant
drop1(sat_glm, test = "Chisq")  # not significant, drop this term
1 - pchisq(sat_glm$deviance, 0)

# Case 2: fit the reduced model, we drop the 3-way interaction 
red_glm <- glm(Freq ~ position * injured + injured * training_load + position * training_load, family = poisson, data = injury_counts)
summary(red_glm)

# Check if the 2-way interactions are significant
drop1(red_glm, test = "Chisq") # drop position:injured as it's not significant

# Case 3: remove the interaction which isn't significant 
red_2_glm <- update(red_glm, . ~ . - position:injured)
summary(red_2_glm)
drop1(red_2_glm, test = "Chisq")

# Assess goodness of fit with H0: the model fits the data adequately
1 - pchisq(red_2_glm$deviance, red_2_glm$df.residual) # 0.8 > 0.05
# We fail to reject H0, there is insufficient evidence to suggest the data doesn't fit the model adequately 

# Select final model: red_2_glm
loglin_final <- red_2_glm 

# Observed and fitted values for the final model
cbind(injury_counts, round = fitted((loglin_final), 1))

# Produce a table of findings
tab_load <- xtabs(~ training_load + injured, data = players)

injury_table <- data.frame(
  `Training load` = rownames(tab_load),
  Injured         = as.vector(tab_load[, 2]),   # 2nd column = injured
  Total           = as.vector(rowSums(tab_load)),
  `Injured (%)`   = as.vector(round(100 * prop.table(tab_load, 1)[, 2], 1)),
  check.names = FALSE
)

print(injury_table, row.names = FALSE)

# The logistic model: How do the odds of injury depend on position and training load?


# Perform logistic regression where injury is the response variable 
anova(glm(injured ~ position * training_load,
          family = binomial, data = players),
      test = "Chisq")
# Since both position, position:training_load are not significant, we may consider dropping them

# Model with the main effects only
injury.bin <- glm(injured ~ position + training_load, 
                  family = binomial, data = players)
drop1(injury.bin, test = "Chisq")
# We notice that the position term is not significant here too

# Consider the preferred model: injured ~ training_load
logit_final <- glm(injured ~ training_load, family = binomial, data = players)

