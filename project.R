# Install these packages only if they are not already installed
install.packages(c("R2MLwiN", "lme4", "lmerTest", "ggplot2"))

library(R2MLwiN)
library(lme4)
library(lmerTest)
library(ggplot2)

# Load the dataset
data("jspmix1", package = "R2MLwiN")
dat <- jspmix1

# Inspect data
head(dat)
str(dat)
names(dat)
dim(dat)
summary(dat)

# Number of pupils and schools
nrow(dat)
length(unique(dat$school))

# Missing values
colSums(is.na(dat))

# Prepare variable types
dat$school <- factor(dat$school)
dat$sex <- factor(dat$sex)
dat$fluent <- factor(dat$fluent,
                     levels = c(0, 1, 2),
                     labels = c("Beginner", "Intermediate",
                                "Fully fluent"))

# Check the coding
table(dat$sex)
table(dat$fluent)
table( dat$school)
summary(ja)

##############################################################

# Descriptive statistics
summary(dat$english)
mean(dat$english, na.rm = TRUE)
sd(dat$english, na.rm = TRUE)

# Summary by sex
aggregate(english ~ sex, data = dat,
          FUN = function(x) c(mean = mean(x), sd = sd(x)))

# Summary by fluency
aggregate(english ~ fluent, data = dat,
          FUN = function(x) c(mean = mean(x), sd = sd(x)))

# Figure 1: Distribution of English scores
ggplot(dat, aes(x = english)) +
  geom_histogram(bins = 30, colour = "black") +
  labs(title = "Distribution of Year 3 English scores",
       x = "English score", y = "Number of pupils") +
  theme_minimal()

# Figure 2: Raven's score against English score
ggplot(dat, aes(x = ravens, y = english)) +
  geom_point(alpha = 0.4) +
  geom_smooth(method = "lm", se = TRUE) +
  labs(title = "Raven's score and Year 3 English score",
       x = "Raven's score in Year 1",
       y = "English score in Year 3") +
  theme_minimal()

# Figure 3: English scores by sex
ggplot(dat, aes(x = sex, y = english)) +
  geom_boxplot() +
  labs(title = "English scores by sex",
       x = "Sex", y = "English score") +
  theme_minimal()

# Figure 4: English scores by fluency
ggplot(dat, aes(x = fluent, y = english)) +
  geom_boxplot() +
  labs(title = "English scores by Year 1 fluency",
       x = "English fluency", y = "English score") +
  theme_minimal()

# Figure 5: English score distributions by school
ggplot(dat, aes(x = school, y = english)) +
  geom_boxplot() +
  labs(title = "English scores across schools",
       x = "School", y = "English score") +
  theme_minimal() +
  theme(axis.text.x = element_blank(),
        axis.ticks.x = element_blank())

#####################################################

# Baseline regression ignoring school clustering
lm_model <- lm(
  english ~ ravens + fluent + sex,
  data = dat
)

summary(lm_model)
confint(lm_model)
AIC(lm_model)
BIC(lm_model)

########################################################

# Empty random-intercept model
m0 <- lmer(
  english ~ 1 + (1 | school),
  data = dat,
  REML = FALSE
)

summary(m0)
VarCorr(m0)

# Extract variance components
vc <- as.data.frame(VarCorr(m0))

school_var <- vc$vcov[vc$grp == "school"]
residual_var <- sigma(m0)^2

# Intraclass correlation coefficient
ICC <- school_var / (school_var + residual_var)

cat("Between-school variance:", school_var, "\n")
cat("Within-school variance:", residual_var, "\n")
cat("ICC:", ICC, "\n")
cat("Percentage of variance between schools:", 100 * ICC, "%\n")

##################################################################

# Intercept-only ordinary linear regression
lm_empty <- lm(english ~ 1, data = dat)

# Likelihood ratio comparison
anova(lm_empty, m0)




###################################################################


# Model 1: Raven's score
m1 <- lmer(
  english ~ ravens + (1 | school),
  data = dat,
  REML = FALSE
)

# Model 2: Raven's score, fluency and sex
m2 <- lmer(
  english ~ ravens + fluent + sex + (1 | school),
  data = dat,
  REML = FALSE
)

# Compare models
AIC(m0, m1, m2)
BIC(m0, m1, m2)

# Nested likelihood ratio tests
anova(m0, m1)
anova(m1, m2)

# Full model estimates
summary(m2)
confint(m2, method = "Wald")


#################################################################

# Select the full model for initial diagnostics
final_model <- m2

# Extract fitted values and conditional residuals
fitted_values <- fitted(final_model)
residual_values <- resid(final_model)

# Figure 6: Residuals against fitted values
plot(fitted_values, residual_values,
     xlab = "Fitted values",
     ylab = "Conditional residuals",
     main = "Residuals versus fitted values")
abline(h = 0, lty = 2)

# Figure 7: Normal Q-Q plot
qqnorm(residual_values,
       main = "Normal Q-Q plot of residuals")
qqline(residual_values)

# Figure 8: Residuals by school
boxplot(residual_values ~ dat$school,
        xlab = "School",
        ylab = "Conditional residuals",
        main = "Residuals by school",
        outline = FALSE)

# Figure 9: Random intercepts by school
random_intercepts <- ranef(final_model)$school[, 1]

dotchart(sort(random_intercepts),
         xlab = "Estimated school random intercept",
         main = "School-level random intercepts")

# Supplementary normality test
shapiro.test(residual_values)



##############################################################


m3 <- lmer(
  english ~ ravens + fluent + sex +
    (1 + ravens | school),
  data = dat,
  REML = FALSE
)

summary(m3)

# Compare with the random-intercept model
anova(m2, m3)
AIC(m2, m3)
BIC(m2, m3)

########################################################
