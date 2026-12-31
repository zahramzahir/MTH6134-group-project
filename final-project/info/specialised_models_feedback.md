# Specialised models notes

## Part 1: Understanding the code 

### Section 1: Read and prepare data

- Created a new variable, results which merges goals_scored and goals_conceded
- This becomes the response variable, an ordinal ranking of loss vs draw vs win

### Section 5: The proportional odds assumption

- Testing whether each explanatory variable is associated with the response variable
- Is playing at home and opponent’s rank linked to game status?
- Used a multinomial model to check the simplicity of the proportional odds model
- Used logistic regression models to check the effects of the explanatory variables on the response

### Section 7: Residuals and influential matches

- Identified outliers, for ordinal data, and influential observations and produced a plot 

# Part 2: Code feedback

### Section 6: Goodness of fit

- Since this is an informal assessment, with no evidence of a hypothesis test or test statistic, rename to something along the lines of Assessing model fit

### Section 7: Residuals and influential matches

- Since residuals are absent in this section, it would be best to rename to Diagnostics

### Section 8: Odds ratios and 95% confidence intervals & predicted probabilities

- Consider renaming to Model interpretation


## Feedback specific to the write-up

### Section 2: Exploratory analysis

- Pick a table to describe in the initial analysis of the variables 

### Section 3: Proportional odds model

- Explain the parameter each model takes, and why you have chosen to do this

### Section 4: Model selection

- Report coefficients, hypothesis testing for the provisional model showing evidence of model selection

### Section 5: The proportional odds assumption

- State the hypotheses and results for the multinomial model
- Evaluate the AIC value for model comparison
- Interpret the table which checks proportional odds

### Section 6: Goodness of fit

- Provide the summary, alongside the assumptions made here

### Section 7: Residuals and influential matches

- Explain the sensitivity analysis, and the plot produced

### Section 8: Odds ratios and 95% confidence intervals & predicted probabilities

- Interpret all of the respective values in the context of the question as well as the plot
