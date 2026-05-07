# GRR
# ASTM F1469-99
# Cliff Long
# 2019-09-07



# LOAD PACKAGES ###############################################################

library(readxl)
library(janitor)
library(dplyr)
library(ggplot2)
library(broom)


# packages for GRR
library(SixSigma)
library(gageRR)


# packages for varcomp model
library(lme4)
library(lmerTest)



# LOAD FUNCTIONS ##############################################################

# normal probability plot with confidence bands
res_qqplot_fn <- function(fndat){
  require(qqplotr)
  
  fndat <- as.data.frame(fndat)
  names(fndat) <- "residuals"
  
  ggout <- ggplot(data = fndat, mapping = aes(sample = residuals)) +
    stat_qq_band() +
    stat_qq_line() +
    stat_qq_point() +
    labs(x = "Theoretical Quantiles", y = "Sample Quantiles")
  
  return(ggout)
}



# LOAD DATA ###################################################################

fpath <- "GRR ASTM F1469.xlsx"
fsheet <- "data"

d0 <- read_excel(path = fpath, sheet = fsheet)

glimpse(d0)


# set specs

lsl <- 33
usl <- 38
tol <- usl - lsl

studysigma <- 5.15
#studysigma <- 6


# ANALYSIS ####################################################################


## using SixSigma package -----------------------------------------------------

grr1 <- ss.rr(var = 'reading', part = 'part', appr = 'operator', 
             lsl = lsl, usl = usl, sigma = studysigma, data = d0,
             main = "Six Sigma Gage R&R Study", sub = "", alphaLim = 0.05,
             errorTerm = "interaction", digits = 4)


## using qcc package - Xbar/R method ------------------------------------------

grr_xbar <- grr_calc(data = d0, part = 'part', operator = 'operator', meas = 'reading', 
                     LSL = lsl, USL = usl, method = "xbar_r")

grr_xbar
                 


## using qcc package - ANOVA method -------------------------------------------

grr_anova <- grr_calc(data = d0, part = 'part', operator = 'operator', meas = 'reading', 
                      LSL = lsl, USL = usl, method = "anova")

grr_anova




## using variance components model --------------------------------------------
# https://stat.ethz.ch/~meier/teaching/anova/random-and-mixed-effects-models.html

# glimpse(d0)

d1 <- d0 %>% 
  mutate(partF = factor(part), 
         operatorF = factor(operator))


# interaction plot operator*part
xtabs(~ operatorF + partF, data = d1)
with(d1, interaction.plot(x.factor = partF, trace.factor = operatorF, response = reading))


# without interaction
fit1x <- lmer(reading ~ (1|partF) + (1|operatorF), REML = TRUE, data = d1)

# with interaction
fit1y <- lmer(reading ~ (1|partF) + (1|operatorF) + (1|partF:operatorF), REML = TRUE, data = d1)


# assign just one
# fit1 <- fit1x  # without interaction term
# fit1 <- fit1y  # with interaction term



# GRR output - model summary
summary(fit1)


# GRR - anova table
ranova(fit1)


# GRR output - Variance Components
vcor <- data.frame(VarCorr(fit1)) %>% select(-var2)

varcomp_tbl <- vcor %>% 
  select(-sdcor) %>% 
  rename(var_comp = vcov) %>% 
  rename(component = var1) %>% 
  mutate(pct_var_contrib = 100*var_comp/sum(var_comp)) %>% 
  mutate(component = case_when(grp == "partF" ~ "part-to-part", 
                               grp == "operatorF" ~ "Reproducibility",
                               grp == "Residual" ~ "Repeatability"))

varcomp_tbl


# GRR output - Study Variation

studyvar_tbl <- varcomp_tbl %>% 
  mutate(stddev_comp = sqrt(var_comp), 
         study_var = stddev_comp * studysigma, 
         pct_study_var = 100*study_var/sum(study_var),
         pct_tolerance = 100*study_var/tol) %>% 
  select(-var_comp) %>% 
  select(-pct_var_contrib)

studyvar_tbl



# verify model assumptions ----------------------------------------------------


# verify model assumptions - prep data
d1$fit <- fitted(fit1)
d1$resid <- residuals(fit1)
d1$stdres <- rstudent(fit1)


# plot residuals vs fitted values
d1 %>% 
  ggplot(aes(x = fit, y = resid)) + 
  geom_point() + 
  geom_hline(yintercept = 0, linetype = 2, color = 'blue') + 
  ggtitle("Residuals vs Fitted") + 
  NULL



# plot studentized residuals vs fitted values
d1 %>% 
  ggplot(aes(x = fit, y = stdres)) + 
  geom_point() + 
  geom_hline(yintercept = 0, linetype = 2, color = 'blue') + 
  geom_hline(yintercept = c(-3, 3), linetype = 2, color = 'red') + 
  ggtitle("Studentized Residuals vs Fitted") + 
  NULL



# verify movel assumption - model residual normality
res_qqplot_fn(residuals(fit1))




# END CODE ####################################################################