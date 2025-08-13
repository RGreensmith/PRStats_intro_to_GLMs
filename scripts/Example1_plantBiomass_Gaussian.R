# Example1 - plant biomass data Gaussian (identity link) example


url = "https://raw.githubusercontent.com/niamhmimnagh/FGLM01---Introduction-to-Generalised-Linear-Models/refs/heads/main/data/plant_biomass.txt"
plant_biomass = read.table(url, header = TRUE, sep = "\t")
head(plant_biomass)

# Exploratory data analysis - checking what the data is like to decide on what model to
table(plant_biomass$plot_id) # shows that each plot was sampled once (if the sampling is uneven then it violates independence)

range(plant_biomass$Rainfall_mm) # if you don't have 0 rainfall you cant rely on the intercept estimate being correct because its had to extrapolate
# what about if you're scaling the data?
range(plant_biomass$Biomass_gm2) #

# Visualise the relationship between rainfall and biomass -----------------

plot(plant_biomass$Rainfall_mm, plant_biomass$Biomass_gm2)
abline(lm(plant_biomass$Biomass_gm2~plant_biomass$Rainfall_mm))
# variance is maybe more different at lower rainfall but its alright to do a lm


# Fit linear model using lm() ---------------------------------------------

fit_lm = lm(Biomass_gm2 ~ Rainfall_mm, data = plant_biomass)
summary(fit_lm) #

# cant do anything with the intercept because we don't have rainfall == 0 in the data
# Rainfall_mm Estimate is telling us that for a 1mm increase in rainfall, we expect to see an increase of 0.58/m2 of plant biomass
# t value is the estimate divided by std error
# p value is the prob of getting a test stat as much as 15.9, our p value is small
## so that tells us that the
### HO: rainfall does not have an effect on plant biomass
### Ha: rainfall does have an effect on plant biomass
### our p value is very small - we conclude that rainfall does have a significant effect on plant biomass
# how far the observed vals are from the predicted vals
# Degrees of freedom is the amount of data minus parameters
# if resid std error is small compared to the data is a good thing
# multiple r-squared how much variation of the data is acounted for
# adjusted r squared is adjusted for how many parameters you have
# rainfall accounts for approx 84% of the variation in the data
# residual se = ~75 -
## observations lie between 200 - 1000gm2
## error size relative to the data
75/600 # gives us 0.125 (error is 12.5%)
# up to 15% is fine in ecology although it depends on the analysis


# Fit the same model using the glm function -----------------------------------------------------------

fit_glm = glm(Biomass_gm2 ~ Rainfall_mm,
              family = gaussian(link = identity),
              data = plant_biomass)
summary(fit_glm)

coef(fit_lm)
coef(fit_glm)
# the coefficients are the same

plot(fitted(fit_lm),fitted(fit_glm)) # fitted are the predicted values
# Plot shows the fitted values are the same


# Diagnostic Checks -------------------------------------------------------

plot(fitted(fit_glm),resid(fit_glm))
# we expect a randomly scattered cloud of points, and not a pattern in the data - we want a roughly constant set
# isolated extreme points = outliers or influential obs

# check normality using a Q-Q plot
## compares the quantiles of the resid vs quantiles of the theoretical normal distribution
qqnorm(resid(fit_glm))
# y axis is our quants and the x is theoretical quants of the normal distribution
## shows that its a good distribution for the data
# if you see curvature or funneling shape - then consider maybe transforming data, or use different distribution
# the funneling is the thing that allows us to check for homogeneity

# Predicting new values ---------------------------------------------------

url = "https://raw.githubusercontent.com/niamhmimnagh/FGLM01---Introduction-to-Generalised-Linear-Models/refs/heads/main/data/plant_biomass_new.txt"
plant_biomass_new = read.table(url, header = T, sep = "\t")
head(plant_biomass_new)

# we have fitted our glm - now we can use it to predict biomass for new data

pred_glm = predict(fit_glm, newdata = plant_biomass_new, type = 'link', se.fit = TRUE)
summary(pred_glm)

fit_mean = pred_glm$fit
se_mean = pred_glm$se.fit
plot(fit_mean, plant_biomass_new$Biomass_gm2,
     xlab = "fitted",
     ylab = "observed")
# shows its predicting fairly well
