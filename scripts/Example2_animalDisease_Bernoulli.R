# Bernoulli model of disease ----------------------------------------------

url = "https://raw.githubusercontent.com/niamhmimnagh/FGLM01---Introduction-to-Generalised-Linear-Models/refs/heads/main/data/disease_presence.txt"
disease_presence = read.table(url, header = TRUE, sep = '\t')
head(disease_presence)

plot(disease_presence$Age, disease_presence$Disease)
# if plots on y axis doesn't fall on 0 or 1 then there's a problem if the data is supposed to be binary
# looks like there might be an effect of age

range(disease_presence$Age) # do we have 0 age data - yes

# fit a logistic glm - glm with binary data (using a Bernoulli distribution)
fit = glm(Disease ~ Age,
          family = binomial(link = "logit"),
          data = disease_presence
)
summary(fit)
# the intercept is -2.35 which tells us the estimated log-odds of disease for an animal that is 0 years old
# convert this to a probability: probability = exp(log odds)/(1+exp(log odds))
exp(-2.35)/(1+exp(-2.35)) # prob of disease in an animal that is 0 years

# estimate for age = 0.317 - for each additional year of age, the log odds increases by
# convert to odds - exp(log_odds)
exp(0.317) # for each add year of age the odds of an animal having this disease increases by an average of

# p value ~ prob of observing a z as large as the one we see. if the null
# H0: age is not a sig predictor of disease
# Ha: age is a significant pred of diseaes

# null deviance - resid deviance difference
## how much of a better fit your getting by using your predictors vs not using them
## the drop of deviance tells us that the model with age fits much better than the
### gives strong evidence that age explains part of the variation in diseases status

# predict probability of disease at specific ages:
ages_of_interest = data.frame(Age = c(2, 5, 8, 12))
disease_predictions = predict(fit, newdata = ages_of_interest, type = "link", se.fit = TRUE)
predictions = plogis(disease_predictions$fit) # taken log odds predictions and transformed them into prob predictions
