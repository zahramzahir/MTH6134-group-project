## Zahra Z – Normal Linear Regression

- The guidelines specified using a linear regression model, requiring a continuous response variable. I chose minutes played to investigate how a player's age, BMI, training load intensity and injury status relate to their playing time.
- I also considered age and BMI as alternative response variables, but ultimately chose minutes played to make the investigation more football-focused, rather than focusing solely on players' physical characteristics.

## Iman – Linear Regression Diagnostics

- I treated training load as a factor so the model did not assume each step from 1 to 5 has the same effect.
- I checked the model for outliers, leverage and influential points. No outliers were found, but four players were influential. Removing them weakened the training-load effect, so I noted that this result depends on a few players.
- I also noted that 16 players reached the maximum of 3960 minutes, which the linear model does not account for.

## Rayyan – Binomial Regression Diagnostics

- I ran the diagnostics on model2 (age, training load and previous injuries) because it had the lower AIC and adding position was not significant (likelihood ratio test p = 0.43).
- The residual plots show two bands because the response is 0/1, which is expected. 11 players were just over the Cook's distance cut-off of 8/(n - 2p), but the largest value was only about 0.025, so I did not remove anyone.

## Rayyan – Contingency Tables I

- I grouped training load into Low (1-2), Medium (3) and High (4-5) because only 20 players had a load of 1.
- Position on its own wasn't linked to injury. In the log-linear model I dropped the position:injury term but kept training load:injury, so injury depends on training load, not position.
- A few cells had small fitted counts (under 5), so those parts of the table are less reliable.

## Zafir - Poisson regression for goals_scored
- Response: goals_scored, because goals are counts, so Poisson with log link.
- Poisson assumption checked: dispersion 0.99, so no overdispersion.
- Match 8 (8 goals, home vs rank 24) had the largest Cook's distance (0.64).
  Without it, opponent_rank goes from 0.054 (p = 0.005) to 0.034 (p = 0.105)
  and home from 0.693 (p = 0.011) to 0.534 (p = 0.061). So the conclusions
  depend on one match.
- Decision: kept match 8 in the model and reported both fits, because it is a
  real result, not a data error.

## Iman – Contingency Tables II
- I replaced position with age group because Week 8 showed position wasn't linked to injury, but the binomial models found age was. I grouped age into 17-22, 23-26 and 27-36 so the groups were a similar size, and kept the same training load groups as Week 8.
- The three-way interaction and the age:load interaction weren't needed, so in the final model injury depends on both age and training load. The model fits well (deviance 10.38 on 8 df, p = 0.24).
- The training load odds ratios were the same as in Week 8, so adding age didn't change that result.

## Zahra Z - Contingency Tables II
- I wanted to create a realistic contingency table with only count data so I replaced the age variable with position.
- I debated between position and previous_injuries, it was more suitable to fit the model using postition.
- When fitting my logistic regression model, the response should be binary hence I used injured to compare the odds of injury between position and training_load.

## Eseosa ## - Binomial Regression
- Considered whether to model individual observations or grouped binomial data.
- Used likelihood ratio tests to assess whether additional model complexity was justified.

## Zahra A- Introductions to GLMS

- I chose injury as the response variable and used a binomial GLM with logic link because injury is a binary outcome
- I decided to remove position, BMI and minutes played because they did not significantly improve the model. This reduced the AIC from 554.22 to 547.27.
- After checking residuals, leverage and cooks distance, we decided to keep all observations because none were excessively influential or contained apparent data errors.
- I identified an interaction between age and training load (p<0.001) and recommended exploring this further to improve the model.

## Zahra A- Poisson regression

- Chose goals conceded as the response variable to investigate defensive performance rather than attacking performance.
- Selected a poisson model with log link because goals conceded are count data.
- Used home matches as the reference category to compare defensive performance at home and away.
- Included dispersion, residuals, leverage and cooks distance to assess model and suitability.
- decided to compare the model with and without the most influential match rather than automatically removing it from the dataset.
  
## Zahra A- Specialised models

- Chose match result and the response variable to investigate overall team performance.
- Selected ordinal logistic regression because the outcomes are ordered as loss, draw and win.
- Used home matches as the reference category and opponent rank as an explanatory variable.
- Compared cumulative logistic models and observed fitted results to assess model suitability.
- Decided to compare the model with and without the least probable match result to check the suitability of the model.

## Rayyan – Specialised Models

- I used a proportional odds model because the match result (loss, draw, win) has a natural order.
- Both home/away and opponent rank were needed, but their interaction wasn't (p = 0.60).
- A multinomial model that ignores the ordering had a higher AIC, so the proportional odds model was kept.
