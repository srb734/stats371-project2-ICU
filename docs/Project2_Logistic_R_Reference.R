# STA 371 | Project 2 | Logistic Regression R Reference
# Replace dat, Y, X, and G with your dataset and variable names.
# Y must be numeric 0/1, with 1 representing your event of interest.
# X is quantitative; G is categorical. Adapt to your chosen predictors.
# These are examples, not a list of every command you must run.

# QUESTION 7: Explore the original data
str(data)
table(dat$Y)
# Categorical predictor: counts and conditional proportions
 tab <- table(dat$G, dat$Y)
 tab
 prop.table(tab, margin = 1)
 barplot(t(prop.table(tab, 1)), beside = TRUE, legend.text = TRUE,
         xlab = "Group", ylab = "Observed proportion", ylim = c(0, 1))
# Quantitative predictor: choose meaningful interval boundaries.
# The boundaries below are examples only; change them to suit your data.
dat$XGroup <- cut(dat$X, breaks = c(-Inf, 20, 40, 60, Inf))
table(dat$XGroup, dat$Y)
prop.table(table(dat$XGroup, dat$Y), 1)
p <- tapply(dat$Y, dat$XGroup, mean, na.rm = TRUE)
barplot(p, ylim = c(0, 1), ylab = "Observed proportion of successes")
boxplot(X ~ Y, data = dat)
# Grouping X for exploration does not require grouping it in the model.

# QUESTION 8: Fit and justify a model
# Use the formula appropriate to your research question.
# Simple model: glm(Y ~ X, family = binomial, data = dat)
dat$G <- factor(dat$G)
model <- glm(Y ~ X + G, family = binomial, data = dat)
summary(model)
# Explain your event of interest and predictor choices in words.

# QUESTION 9: Assess model conditions
# Independence: discuss the study design and observational units.
plot(fitted(model), residuals(model, type = "deviance"),
     xlab = "Fitted probability", ylab = "Deviance residual")
abline(h = 0, lty = 2)
# Two curved bands are expected for a binary response. Large residuals
# indicate poorly predicted observations; the bands alone do not establish fit.

# Empirical logit plot: quantitative predictor in a simple model.
# Use the observations included in your fitted model for diagnostics.
# For a simple model, first fit model <- glm(Y ~ X, family=binomial, data=dat).
d <- model.frame(model)
d$XGroup <- cut(d$X, breaks = c(-Inf, 20, 40, 60, Inf))
# Calculate group counts and successes.
n <- tapply(d$Y, d$XGroup, length)
s <- tapply(d$Y, d$XGroup, sum)
xbar <- tapply(d$X, d$XGroup, mean)
# Adjusted empirical logit: add 0.5 to successes and failures
# to avoid infinite logits when all outcomes in a group are identical.
logit <- log((s + 0.5)/(n - s + 0.5))
n
plot(xbar, logit, pch = 19, xlab = "Mean X within interval",
     ylab = "Adjusted empirical logit")
# For a multiple model with a categorical predictor, examine the
# relationship within its levels rather than pooling across them.
# The following example assumes G is a factor in the fitted model.
# Use the same intervals for each level.
emp <- aggregate(cbind(X, Y) ~ XGroup + G, data = d, FUN = mean)
counts <- aggregate(Y ~ XGroup + G, data = d, FUN = length)
names(counts)[3] <- "n"
emp <- merge(emp, counts, by = c("XGroup", "G"))
emp$Logit <- log((emp$Y * emp$n + 0.5)/
                 (emp$n * (1 - emp$Y) + 0.5))
emp
plot(emp$X, emp$Logit, col = as.integer(emp$G), pch = 19,
     xlab = "Mean X within interval", ylab = "Adjusted empirical logit")
legend("topright", legend = levels(emp$G),
       col = seq_along(levels(emp$G)), pch = 19)
# Look for approximate linearity within groups; parallel trends are
# consistent with an additive logit model. Small groups limit evidence.
# For several quantitative predictors, an unadjusted empirical logit plot
# is only preliminary. An optional conditional diagnostic is below.
# Example: if model includes X, Z and G, compare linear and flexible X:
# flexible <- update(model, . ~ . - X + splines::ns(X, df = 3))
# anova(model, flexible, test = "Chisq")
# Optional graphical comparison, holding Z and G at chosen values:
# grid <- data.frame(X = seq(min(d$X), max(d$X), length.out = 100),
#                    Z = median(d$Z), G = levels(d$G)[1])
# plot(grid$X, predict(model, grid, type = "link"), type = "l",
#      xlab = "X", ylab = "Estimated logit")
# lines(grid$X, predict(flexible, grid, type = "link"), col = "red")
# Repeat for other quantitative predictors as appropriate. This optional
# method compares fitted shapes; it is not a plot of observed logits.
# Discuss concerns and limitations rather than claiming assumptions are proven.

# QUESTION 10: Interpret and conduct inference
summary(model)
# Estimated odds ratios (conditional on other predictors)
exp(coef(model))
# 95% Wald confidence intervals for odds ratios
exp(confint.default(model))
# Wald tests for individual coefficients are in summary(model).
# Optional overall likelihood-ratio tests for model terms:
drop1(model, test = "Chisq")
# Estimated probability: replace values with meaningful predictor values.
new <- data.frame(X = 40, G = levels(dat$G)[1])
predict(model, newdata = new, type = "response")
# Include every predictor used in your model in newdata.
# Interpret estimates, tests and probabilities in context.

# QUESTIONS 11-13: No additional R procedures are required.
# Synthesize findings, discuss a meaningful limitation, and integrate
# relevant graphs, tables and selected output into one PDF.
