# Notes on Poisson regression draft

Modelling previous injury counts by age, position and BMI.

## Part 1: Understanding the code

### Section 1: Read and prepare data

- Used `complete.cases` to remove missing values
- Used `factor` to assign positions as categories, and `relevel` to set DEF as the reference category
- Created variable `age_c` to set the average age as the reference/baseline age

### Section 2: Exploratory analysis

- Used `aggregate` to separate data and return average previous injuries for each position (ignoring age, BMI)

## Part 2: Feedback

### Section 3: Poisson regression

- State that model 1 is the additive model
- Explain how you simplified model 2 to only include the age:position interaction
  - E.g. Did you use the saturated model (`age * position * bmi`), then drop terms?
- You may replace `family = poisson(link = "log")` with `family = poisson`, as R uses the log link by default
- In the write-up:
  - What question is each model specifically answering?
    - E.g. m1 is investigating whether each variable is associated with previous injuries, after adjusting for the other 2 variables
  - Include an interpretation of each `summary(m1)`, `summary(m2)`
  - Model comparison: when performing `anova`, specify the hypotheses for the likelihood ratio test and interpret both the `anova` and AIC results

## Feedback specific to the write-up

### Section 4: Exploring a non-linear relationship

- Go into further detail about the function `I()`, and why you have decided to use this
- Finally, clarify that m4 is the final, selected model, using the output as evidence, and why

### Section 5: Model interpretation

- Explain the rate ratios in the context of the question

### Section 6: Plot

- Explain the decisions/assumptions made for the plot, e.g. why is the BMI fixed? Is the data simulated?
- Include an interpretation of what the plot tells us

## Additional section needed

### Section 7: Model diagnostics and goodness of fit

- Residual deviance via chi-squared test: state the hypotheses, report the p-value and formally interpret this
- Residual plots (check whether all are necessary):
  - Standardised vs fitted residuals
  - Q-Q plot of standardised residuals
  - Cook's distance
  - Leverage
- Compute the Pearson residuals statistic to check for overdispersion, interpret this value and assess the quasipoisson model for m4 if necessary
