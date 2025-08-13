
# Poisson Example - Bird nests --------------------------------------------

url = "https://raw.githubusercontent.com/niamhmimnagh/FGLM01---Introduction-to-Generalised-Linear-Models/refs/heads/main/data/birds.txt"
birds = read.table(url, header = TRUE, sep = "\t")
head(birds)

#check mean num of nests is changing with variation in vegetation density
plot(birds$Nests, birds$VegDensity)
# there are lines of data because were working with integer data
# Jitter: Jitter spreads out the points a bit so that you can see all of the data. It’s just an aesthetic thing. You can see the difference by taking the plot code from the github script and removing the jitter.
# fit a poisson glm to this data
fit_pois = glm(Nests ~ VegDensity,
               family = poisson(link = "log"),
               data = birds)
summary(fit_pois)

# intercept = in poisson models, the log of the expected number of nests when the vegetation density is 0%
range(birds$VegDensity)
# we have close to zero but there is not actually zero
## therefore the intercept is extrapolated
## estimating the intercept with data we dont have
## so the intercept is not useful

# vegetation density = 0.020
## for each 1% increase in vegetation density, the log of the expected number of nests increases by 0.02

# can look at incidence rate ratios
## which can be easier to interpret
exp(0.020) # gives roughly 1.02 - the mean number of nests is multiblied by 1.02 for every 1% increase in vegetation cover
# so approx 2% increase in the expected number of nests for a 1% increase in vegetation cover

# H0: veg cover does not have significant impact on nest count
# Ha: veg cover does

# p value - prob of seeing these results if H0 was true.
# because our p value is small we can reject the null hypothesis

# the drop in deviance diff (diff between null deviance and residual deviance) suggests that veg cover does explain a portion of the variance in nest count

# incidence rate ratios ---------------------------------------------------

irr = exp(coef(fit_pois))['VegDensity'] # incidence rate ratio


# Predictions for specific vegetation levels -----------------------------------------------------

new_sites = data.frame(VegDensity=c(10,30,60,90))
predictions = predict(fit_pois, newdata = new_sites, type = 'link', se.fit = TRUE)
exp(predictions$fit)#mean no of nests predictions
# the values that have been predicted are not counts
## because its the mean num of nests overall for that site


# Checking mean and variance ----------------------------------------------

# variance shouldn't be massively larger than the mean - then you think about negbin and ZI models
# var greater than mean == overdispersion
pearsons_chisq = sum(residuals(fit_pois,type="pearson")^2)
dispersion = pearsons_chisq/df.residual(fit_pois) # this standardises the statistic by the models degrees of freedom, giving us the dispersion parameter
# num of observations - number of parameters youre estimating
## general rule of thumb = closer to 1 is good for 1
## so our dispersion is good because its 1.15606
## anything less than 1.5 is alright

# Poisson dispersion parameter
# <1.5: alright
# >1.5: indication of overdispersion in your data - violates the assumption of poisson, so you can use negative binomial, and if theres a lot of zero-inflated data you can use ZI poisson or ZI negbin, negbin is a good place to start


