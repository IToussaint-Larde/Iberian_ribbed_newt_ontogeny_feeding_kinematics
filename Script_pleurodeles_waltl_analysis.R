##################      --- SCRIPT PLEURODELES WALTL ---      ################## 
#                                                                              #
################################################################################



########################
#Data preparation
########################



### LIBRARY NEEDED

# List of necessary packages
packages <- c("readxl", "lmerTest", "ggpubr", "rstatix")
# Install only if the package is not already installed
for (pkg in packages) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    install.packages(pkg)
  }
}

library(readxl) 
library(lmerTest)
library(ggpubr)
library(ggplot2)
library(rstatix)
library(dplyr)
library(broom)
library(purrr)
library(writexl)



### OPENING THE DATA Table_S1.xlsx available in the supplementary data of the paper

data_initial<-read_excel(file.choose()) 



### TRANSFORMATION OF NUMERICAL DATA IN log1p

data_log <- data_initial # copie
numeric_cols <- sapply(data_initial, is.numeric)  # detection column with numerical data
data_log[numeric_cols] <- log1p(data_initial[numeric_cols])#We use the log1p function to avoid problems with values=0.

data_log$ind <- as.factor(data_log$ind)



############################################
#STATISTICAL ANALYSIS VARIABLE PER VARIABLE
############################################



###MGA_degree###################################################################


##fit the data to a mixed model with random effects for ind and taking into account the interaction
Model_MGA <- lmer(MGA_degree ~ developmental_stage*SVL_cm + (1 | ind), data = data_log, REML=FALSE)
summary(Model_MGA)

##verification of residuals normality
ggqqplot(residuals(Model_MGA))

##type II ANCOVA
anova(Model_MGA, type=2)
#Type II Analysis of Variance Table with Satterthwaite's method
#                            Sum Sq Mean Sq NumDF  DenDF F value  Pr(>F) 
#developmental_stage        0.28884 0.28884     1 18.499  6.1212 0.02324 *
#SVL_cm                     0.12880 0.12880     1 15.772  2.7295 0.11827
#developmental_stage:SVL_cm 0.25460 0.25460     1 17.741  5.3956 0.03229 *
#l'interaction est significative 

##Linear_regression

#visualization
data_log$developmental_stage <- factor(data_log$developmental_stage, levels = c("Larva", "Metamorph"))#Pour que l'ordre des facteurs soit larve puis Metamorph
plot_MGA<-ggplot(data_log, aes(y=MGA_degree, x=SVL_cm, colour=developmental_stage))+
  geom_point()+
  geom_smooth(method="lm")+ 
  labs(x = "SVL log10", y = "MGA", title = "Maximum gape angle in regard to size")+
  stat_regline_equation(aes(label =  paste(..eq.label.., ..rr.label.., sep = "~~~~"), color = developmental_stage))+
  theme_minimal()
#MGA increases with size in larvae and metamorphs, but even more rapidly in metamorphs than in larvae.

# Calculation of regressions by stage
regressions_stage <- data_log %>%
  group_by(developmental_stage) %>%          # separate by stage
  do(tidy(lm(MGA_degree ~ SVL_cm, data = .))) %>% # regression calculation
  filter(term == "SVL_cm")                     # keep only the slope
# Information recovery : slope, intercept, p-value, R², 95% CI
regressions_MGA <- data_log %>%
  group_by(developmental_stage) %>%
  do({
    modele <- lm(MGA_degree ~ SVL_cm, data = .)
    coef <- coef(modele)
    slope <- coef["SVL_cm"]
    intercept <- coef["(Intercept)"]
    # Standard errors
    se_slope <- summary(modele)$coefficients["SVL_cm", "Std. Error"]
    se_intercept <- summary(modele)$coefficients["(Intercept)", "Std. Error"]
    # p-value et R²
    p_value <- summary(modele)$coefficients["SVL_cm", "Pr(>|t|)"]
    R2 <- summary(modele)$r.squared
    CI <- confint(modele, level = 0.95)["SVL_cm", ]
    # Build the Slope and Intercept columns in “value ± standard error” format.
    slope <- paste0(round(slope, 3), " ± ", round(se_slope, 3))
    intercept <- paste0(round(intercept, 3), " ± ", round(se_intercept, 3))
    
    data.frame(
      slope = slope,
      intercept = intercept,
      p_value = p_value,
      R2 = R2,
      CI_lower = CI[1],
      CI_upper = CI[2]
    )
  })

# Print
regressions_MGA
#developmental_stage slope         intercept      p_value     R2 CI_lower CI_upper
#Larva               0.287 ± 0.15  3.011 ± 0.177 0.0594   0.0373  -0.0116    0.586    #non significant pvalue
#Metamorph           2.152 ± 0.511 -0.63 ± 1.061 0.000117 0.278    1.12      3.18     #significant pvalue



###TMG_ms#######################################################################


##fit the data to a mixed model with random effects for ind and taking into account the interaction
Model_TMG <- lmer(TMG_ms ~ developmental_stage*SVL_cm + (1 | ind), data = data_log, REML=FALSE)
summary(Model_TMG)

##verification of residuals normality
ggqqplot(residuals(Model_TMG))

##Type II ANCOVA
anova(Model_TMG, type=2)
#Type II Analysis of Variance Table with Satterthwaite's method
#                            Sum Sq Mean Sq NumDF  DenDF F value    Pr(>F) 
#developmental_stage        1.64577 1.64577     1 20.660 36.5290 5.733e-06 ***
#SVL_cm                     0.39744 0.39744     1 13.888  8.8214   0.01021 *
#developmental_stage:SVL_cm 1.64207 1.64207     1 18.672 36.4469 8.937e-06 ***
#interaction significative 

##linear regression

#visualization
data_log$developmental_stage <- factor(data_log$developmental_stage, levels = c("Larva", "Metamorph"))#Pour que l'ordre des facteurs soit larve puis Metamorph
plot_TMG<-ggplot(data_log, aes(y=TMG_ms, x=SVL_cm, colour=developmental_stage))+
  geom_point()+
  geom_smooth(method="lm")+ 
  labs(x = "SVL log10", y = "TMG", title = "Time to maximum gape in regard to size")+
  stat_regline_equation(aes(label =  paste(..eq.label.., ..rr.label.., sep = "~~~~"), color = developmental_stage))+
  theme_minimal()
#TMG increases with size in larvae and decreases with size in metamorphs.

# Calculation of regressions by stage
regressions_stage <- data_log %>%
  group_by(developmental_stage) %>%          # separate by stage
  do(tidy(lm(TMG_ms ~ SVL_cm, data = .))) %>% # regression calculation
  filter(term == "SVL_cm")                     # keep only the slope
# Information recovery slope, intercept, p-value, R², 95% CI
regressions_TMG <- data_log %>%
  group_by(developmental_stage) %>%
  do({
    modele <- lm(TMG_ms ~ SVL_cm, data = .)
    coef <- coef(modele)
    slope <- coef["SVL_cm"]
    intercept <- coef["(Intercept)"]
    # Standard errors
    se_slope <- summary(modele)$coefficients["SVL_cm", "Std. Error"]
    se_intercept <- summary(modele)$coefficients["(Intercept)", "Std. Error"]
    # p-value et R²
    p_value <- summary(modele)$coefficients["SVL_cm", "Pr(>|t|)"]
    R2 <- summary(modele)$r.squared
    CI <- confint(modele, level = 0.95)["SVL_cm", ]
    # Build the Slope and Intercept columns in “value ± standard error” format.
    slope <- paste0(round(slope, 3), " ± ", round(se_slope, 3))
    intercept <- paste0(round(intercept, 3), " ± ", round(se_intercept, 3))
    
    data.frame(
      slope = slope,
      intercept = intercept,
      p_value = p_value,
      R2 = R2,
      CI_lower = CI[1],
      CI_upper = CI[2]
    )
  })

# Print
regressions_TMG
#developmental_stage slope         intercept      p_value    R2 CI_lower CI_upper
#Larva               1.353 ± 0.15  1.293 ± 0.176 2.07e-14 0.465     1.06    1.65    #significant pvalue
#Metamorph           -1.685 ± 0.36 6.928 ± 0.747 2.52e- 5 0.323    -2.41   -0.961   #significant pvalue



###MG_cm########################################################################


##fit the data to a mixed model with random effects for ind and taking into account the interaction
Model_MG <- lmer(MG_cm ~ developmental_stage*SVL_cm + (1 | ind), data = data_log, REML=FALSE)
summary(Model_MG)

##verification of residuals normality
ggqqplot(residuals(Model_MG))#excess kurtosis

##Type II ANCOVA
anova(Model_MG, type=2)
#Type II Analysis of Variance Table with Satterthwaite's method
#                              Sum Sq   Mean Sq NumDF  DenDF F value  Pr(>F) 
#developmental_stage        0.0000917 0.0000917     1 18.588  0.0337 0.85642
#SVL_cm                     0.0167863 0.0167863     1 15.923  6.1625 0.02459 *
#developmental_stage:SVL_cm 0.0000002 0.0000002     1 17.849  0.0001 0.99412
#pas d'interaction significative seule la taille est significative


##mixed model without interaction to increase statistical power
Model2_MG <- lmer(MG_cm ~ developmental_stage + SVL_cm + (1 | ind), data = data_log, REML=FALSE)
summary(Model2_MG)

##verification of residuals normality
ggqqplot(residuals(Model2_MG))

##Type II ANCOVA
anova(Model2_MG, type=2)
#Type II Analysis of Variance Table with Satterthwaite's method
#                       Sum Sq   Mean Sq NumDF  DenDF F value  Pr(>F) 
#developmental_stage 0.0016652 0.0016652     1 16.571  0.6113 0.44533
#SVL_cm              0.0179743 0.0179743     1 16.625  6.5986 0.02017 *
#MG is impacted by size alone

##linear regression

#visualization
ggplot(data_log, aes(x = SVL_cm, y = MG_cm)) +
  geom_point(aes(color = developmental_stage), size = 2) +  # points colored by stage
  geom_smooth(method = "lm", se = FALSE, color = "black") +   # overall regression
  stat_regline_equation(aes(label = paste(..eq.label.., ..rr.label.., sep = "~~~~")),
                        color = "black") +                     # overall equation
  labs(x = "SVL log10", 
       y = "MG log10", 
       title = "Maximum gape distance in regard to size",
       color = "Developmental stage") +
  theme_minimal()
#MG increases with size

#Equation parameters
equation_MG<-lm(MG_cm ~ SVL_cm, data=data_log)
summary_equation_MG <- summary(equation_MG)
conf_int <- confint(equation_MG, level = 0.95)
# Extract the desired metrics
slope_value <- summary_equation_MG$coefficients[2, 1]
intercept_value <- summary_equation_MG$coefficients[1, 1]
std_error_slope <- summary_equation_MG$coefficients[2, 2]
std_error_intercept <- summary_equation_MG$coefficients[1, 2]
CI_lower <- round(conf_int[2, 1], 3)
CI_upper <- round(conf_int[2, 2], 3)
r_squared <- round(summary_equation_MG$r.squared, 3)
p_value <- round(summary_equation_MG$coefficients[2, 4])
# Replace p-values < 0.001 with “<0.001”
if (p_value < 0.001) {
  p_value <- "<0.001"
} else {
  p_value <- round(p_value, 3)
}
#Build the Slope and Intercept columns in “value ± standard error” format.
slope <- paste0(round(slope_value, 3), " ± ", round(std_error_slope, 3))
intercept <- paste0(round(intercept_value, 3), " ± ", round(std_error_intercept, 3))
# Create a results table
regression_MG <- data.frame(
  slope = slope,
  intercept = intercept,
  p_value = p_value,
  R2 = r_squared,
  CI_lower = CI_lower,
  CI_upper = CI_upper,
  stringsAsFactors = FALSE
)

regression_MG

#        slope    intercept p_value    R2 CI_lower CI_upper
#0.321 ± 0.013 -0.22 ± 0.02  <0.001 0.815    0.296    0.347



###JCD_ms#######################################################################


##fit the data to a mixed model with random effects for ind and taking into account the interaction
Model_JCD <- lmer(JCD_ms ~ developmental_stage*SVL_cm + (1 | ind), data = data_log, REML=FALSE)
summary(Model_JCD)

##verification of residuals normality
ggqqplot(residuals(Model_JCD))

##Type II ANCOVA
anova(Model_JCD, type=2)
#Type II Analysis of Variance Table with Satterthwaite's method
#                           Sum Sq Mean Sq NumDF  DenDF F value    Pr(>F) 
#developmental_stage        3.4567  3.4567     1 23.420 36.5063 3.402e-06 ***
#SVL_cm                     0.0394  0.0394     1 15.954  0.4166    0.5278
#developmental_stage:SVL_cm 3.3632  3.3632     1 21.242 35.5190 6.178e-06 *** 

##linear regression

#visualization
data_log$developmental_stage <- factor(data_log$developmental_stage, levels = c("Larva", "Metamorph"))#Pour que l'ordre des facteurs soit larve puis Metamorph
ggplot(data_log, aes(y=JCD_ms, x=SVL_cm, colour=developmental_stage))+
  geom_point()+
  geom_smooth(method="lm")+ 
  labs(x = "SVL log10", y = "JCD", title = "Jaw closing duration in regard to size")+
  stat_regline_equation(aes(label =  paste(..eq.label.., ..rr.label.., sep = "~~~~"), color = developmental_stage))
#JCD increases with size in larvae but decreases with size in metamorphs.

# Calculation of regressions by stage
regressions_stage <- data_log %>%
  group_by(developmental_stage) %>%          # separate by stage
  do(tidy(lm(JCD_ms ~ SVL_cm, data = .))) %>% # regression calculation
  filter(term == "SVL_cm")                     # keep only the slope
# Information recovery slope, intercept, p-value, R², 95% CI
regressions_JCD <- data_log %>%
  group_by(developmental_stage) %>%
  do({
    modele <- lm(JCD_ms ~ SVL_cm, data = .)
    coef <- coef(modele)
    slope <- coef["SVL_cm"]
    intercept <- coef["(Intercept)"]
    # Standard errors
    se_slope <- summary(modele)$coefficients["SVL_cm", "Std. Error"]
    se_intercept <- summary(modele)$coefficients["(Intercept)", "Std. Error"]
    # p-value et R²
    p_value <- summary(modele)$coefficients["SVL_cm", "Pr(>|t|)"]
    R2 <- summary(modele)$r.squared
    CI <- confint(modele, level = 0.95)["SVL_cm", ]
    # Build the Slope and Intercept columns in “value ± standard error” format.
    slope <- paste0(round(slope, 3), " ± ", round(se_slope, 3))
    intercept <- paste0(round(intercept, 3), " ± ", round(se_intercept, 3))
    
    data.frame(
      slope = slope,
      intercept = intercept,
      p_value = p_value,
      R2 = R2,
      CI_lower = CI[1],
      CI_upper = CI[2]
    )
  })

# Print
regressions_JCD
#developmental_stage slope          intercept            p_value    R2 CI_lower CI_upper
#Larva               1.165 ± 0.241  2.165 ± 0.284  0.00000533    0.199    0.686     1.64  #p_value significative
#Metamorph           -3.328 ± 0.454 10.616 ± 0.942 0.00000000287 0.539   -4.24     -2.41 #p_value significative



###MHA_degree###################################################################


##fit the data to a mixed model with random effects for ind and taking into account the interaction
Model_MHA <- lmer(MHA_degree ~ developmental_stage*SVL_cm + (1 | ind), data = data_log, REML=FALSE)
summary(Model_MHA)

##verification of residuals normality
ggqqplot(residuals(Model_MHA))

##Type II ANCOVA
anova(Model_MHA, type=2)
#Type II Analysis of Variance Table with Satterthwaite's method
#                           Sum Sq Mean Sq NumDF  DenDF F value   Pr(>F)
#developmental_stage        3.7204  3.7204     1 25.473  8.1276 0.008523 **
#SVL_cm                     0.1222  0.1222     1 10.146  0.2670 0.616448 
#developmental_stage:SVL_cm 3.9685  3.9685     1 20.602  8.6695 0.007849 **
#Interaction non significative

##linear regression

#visualization
data_log$developmental_stage <- factor(data_log$developmental_stage, levels = c("Larva", "Metamorph"))#Pour que l'ordre des facteurs soit larve puis Metamorph
ggplot(data_log, aes(y=MHA_degree, x=SVL_cm, colour=developmental_stage))+
  geom_point()+
  geom_smooth(method="lm")+ 
  labs(x = "SVL log10", y = "MHA log10", title = "Maximum head angle in regard to size")+
  stat_regline_equation(aes(label =  paste(..eq.label.., ..rr.label.., sep = "~~~~"), color = developmental_stage))
#MHA increases with size in larvae and decreases with size in metamorphs.

# Calculation of regressions by stage
regressions_stage <- data_log %>%
  group_by(developmental_stage) %>%          # separate by stage
  do(tidy(lm(MHA_degree ~ SVL_cm, data = .))) %>% # regression calculation
  filter(term == "SVL_cm")                     # keep only the slope
# Information recovery slope, intercept, p-value, R², 95% CI
regressions_MHA <- data_log %>%
  group_by(developmental_stage) %>%
  do({
    modele <- lm(MHA_degree ~ SVL_cm, data = .)
    coef <- coef(modele)
    slope <- coef["SVL_cm"]
    intercept <- coef["(Intercept)"]
    # Standard errors
    se_slope <- summary(modele)$coefficients["SVL_cm", "Std. Error"]
    se_intercept <- summary(modele)$coefficients["(Intercept)", "Std. Error"]
    # p-value et R²
    p_value <- summary(modele)$coefficients["SVL_cm", "Pr(>|t|)"]
    R2 <- summary(modele)$r.squared
    CI <- confint(modele, level = 0.95)["SVL_cm", ]
    # Build the Slope and Intercept columns in “value ± standard error” format.
    slope <- paste0(round(slope, 3), " ± ", round(se_slope, 3))
    intercept <- paste0(round(intercept, 3), " ± ", round(se_intercept, 3))
    
    data.frame(
      slope = slope,
      intercept = intercept,
      p_value = p_value,
      R2 = R2,
      CI_lower = CI[1],
      CI_upper = CI[2]
    )
  })

# Print
regressions_MHA
#developmental_stage slope          intercept     p_value     R2 CI_lower CI_upper
#Larva               0.868 ± 0.448  1.079 ± 0.528  0.0557 0.0384  -0.0215    1.76    #pvalue presque significative
#Metamorph           -2.224 ± 1.003 6.814 ± 2.084  0.0316 0.0965  -4.24     -0.204  #significant pvalue



###Mhd_cm###################################################################


##fit the data to a mixed model with random effects for ind and taking into account the interaction
Model_Mhd <- lmer(Mhd_cm ~ developmental_stage*SVL_cm + (1 | ind), data = data_log, REML=FALSE)
summary(Model_Mhd)

##verification of residuals normality
ggqqplot(residuals(Model_Mhd))#excess kurtosis

##Type II ANCOVA
anova(Model_Mhd, type=2)
#Type II Analysis of Variance Table with Satterthwaite's method
#                              Sum Sq   Mean Sq NumDF  DenDF F value  Pr(>F)
#developmental_stage        0.0096826 0.0096826     1 15.699  1.9724 0.17967
#SVL_cm                     0.0288037 0.0288037     1 12.805  5.8676 0.03103 *
#developmental_stage:SVL_cm 0.0102609 0.0102609     1 14.883  2.0902 0.16897 
# no interaction


##mixed model without interaction to increase statistical power
Model2_Mhd <- lmer(Mhd_cm ~ developmental_stage + SVL_cm + (1 | ind), data = data_log, REML=FALSE)
summary(Model2_Mhd)

##verification of residuals normality
ggqqplot(residuals(Model2_Mhd))#excess kurtosis

##Type II ANCOVA
anova(Model2_Mhd, type=2)
#Type II Analysis of Variance Table with Satterthwaite's method
#                       Sum Sq   Mean Sq NumDF  DenDF F value  Pr(>F) 
#developmental_stage 0.0000002 0.0000002     1 15.058  0.0000 0.99500
#SVL_cm              0.0191058 0.0191058     1 15.106  3.9201 0.06623 
#results are not significant anymore for SVL

##linear regression

#visualization
ggplot(data_log, aes(x = SVL_cm, y = Mhd_cm)) +
  geom_point(aes(color = developmental_stage), size = 2) +  # points colored by stage
  geom_smooth(method = "lm", se = FALSE, color = "black") +   # overall regression
  stat_regline_equation(aes(label = paste(..eq.label.., ..rr.label.., sep = "~~~~")),
                        color = "black") +                     # overall equation
  labs(x = "SVL log10", 
       y = "Mhd log10", 
       title = "Maximum depression of the hyoid in regard to size",
       color = "Developmental stage") +
  theme_minimal()
#Mhd increases with size

#Equation parameters
equation_Mhd<-lm(Mhd_cm ~ SVL_cm, data=data_log)
summary_equation_Mhd <- summary(equation_Mhd)
conf_int <- confint(equation_Mhd, level = 0.95)
# Extract the desired metrics
slope_value <- summary_equation_Mhd$coefficients[2, 1]
intercept_value <- summary_equation_Mhd$coefficients[1, 1]
std_error_slope <- summary_equation_Mhd$coefficients[2, 2]
std_error_intercept <- summary_equation_Mhd$coefficients[1, 2]
CI_lower <- round(conf_int[2, 1], 3)
CI_upper <- round(conf_int[2, 2], 3)
r_squared <- round(summary_equation_Mhd$r.squared, 3)
p_value <- round(summary_equation_Mhd$coefficients[2, 4])
# Replace p-values < 0.001 with “<0.001”
if (p_value < 0.001) {
  p_value <- "<0.001"
} else {
  p_value <- round(p_value, 3)
}
#Build the Slope and Intercept columns in “value ± standard error” format.
slope <- paste0(round(slope_value, 3), " ± ", round(std_error_slope, 3))
intercept <- paste0(round(intercept_value, 3), " ± ", round(std_error_intercept, 3))
# Create a results table
regression_Mhd <- data.frame(
  slope = slope,
  intercept = intercept,
  p_value = p_value,
  R2 = r_squared,
  CI_lower = CI_lower,
  CI_upper = CI_upper,
  stringsAsFactors = FALSE
)

regression_Mhd

#        slope     intercept p_value    R2 CI_lower CI_upper
#0.243 ± 0.016 0.018 ± 0.025  <0.001 0.612    0.211    0.276



###TMhd_ms###################################################################


##fit the data to a mixed model with random effects for ind and taking into account the interaction
Model_TMhd <- lmer(TMhd_ms ~ developmental_stage*SVL_cm + (1 | ind), data = data_log, REML=FALSE)
summary(Model_TMhd)

##verification of residuals normality
ggqqplot(residuals(Model_TMhd))

##Type II ANCOVA
anova(Model_TMhd, type=2)
#Type II Analysis of Variance Table with Satterthwaite's method
#                           Sum Sq Mean Sq NumDF  DenDF F value   Pr(>F)
#developmental_stage        1.1728  1.1728     1 33.431  6.5224 0.015389 * 
#SVL_cm                     2.0255  2.0255     1 13.920 11.2644 0.004738 **
#developmental_stage:SVL_cm 1.6909  1.6909     1 27.406  9.4038 0.004829 **
#interaction

##linear regression

#visualization
data_log$developmental_stage <- factor(data_log$developmental_stage, levels = c("Larva", "Metamorph"))#Pour que l'ordre des facteurs soit larve puis Metamorph
ggplot(data_log, aes(y=TMhd_ms, x=SVL_cm, colour=developmental_stage))+
  geom_point()+
  geom_smooth(method="lm")+ 
  labs(x = "SVL log10", y = "TMhd log10", title = "Time to maximum hyoid depression in regard to size")+
  stat_regline_equation(aes(label =  paste(..eq.label.., ..rr.label.., sep = "~~~~"), color = developmental_stage))
#TMhd increases with size in larvae and decreases slightly with size in metamorphs.

# Calculation of regressions by stage
regressions_stage <- data_log %>%
  group_by(developmental_stage) %>%          # separate by stage
  do(tidy(lm(TMhd_ms ~ SVL_cm, data = .))) %>% # regression calculation
  filter(term == "SVL_cm")                     # keep only the slope
# Information recovery slope, intercept, p-value, R², 95% CI
regressions_TMhd <- data_log %>%
  group_by(developmental_stage) %>%
  do({
    modele <- lm(TMhd_ms ~ SVL_cm, data = .)
    coef <- coef(modele)
    slope <- coef["SVL_cm"]
    intercept <- coef["(Intercept)"]
    # Standard errors
    se_slope <- summary(modele)$coefficients["SVL_cm", "Std. Error"]
    se_intercept <- summary(modele)$coefficients["(Intercept)", "Std. Error"]
    # p-value et R²
    p_value <- summary(modele)$coefficients["SVL_cm", "Pr(>|t|)"]
    R2 <- summary(modele)$r.squared
    CI <- confint(modele, level = 0.95)["SVL_cm", ]
    # Build the Slope and Intercept columns in “value ± standard error” format.
    slope <- paste0(round(slope, 3), " ± ", round(se_slope, 3))
    intercept <- paste0(round(intercept, 3), " ± ", round(se_intercept, 3))
    
    data.frame(
      slope = slope,
      intercept = intercept,
      p_value = p_value,
      R2 = R2,
      CI_lower = CI[1],
      CI_upper = CI[2]
    )
  })

# Print
regressions_TMhd
#developmental_stage slope         intercept     p_value     R2 CI_lower CI_upper
#Larva               1.346 ± 0.168 1.91 ± 0.198 3.35e-12 0.404      1.01     1.68  #significant pvalue
#Metamorph           -0.699 ± 0.89 5.176 ± 1.85 4.37e- 1 0.0132    -2.49     1.09 #non significant pvalue



###PCD_ms###################################################################


##fit the data to a mixed model with random effects for ind and taking into account the interaction
Model_PCD <- lmer(PCD_ms ~ developmental_stage*SVL_cm + (1 | ind), data = data_log, REML=FALSE)
summary(Model_PCD)

##verification of residuals normality
ggqqplot(residuals(Model_PCD))

##Type II ANCOVA
anova(Model_PCD, type=2)
#Type II Analysis of Variance Table with Satterthwaite's method
#                            Sum Sq Mean Sq NumDF  DenDF F value    Pr(>F)
#developmental_stage        1.26451 1.26451     1 18.880 22.1750 0.0001552 ***
#SVL_cm                     0.03699 0.03699     1 17.824  0.6487 0.4311876
#developmental_stage:SVL_cm 1.08495 1.08495     1 18.595 19.0262 0.0003510 ***
#interaction

##linear regression

#visualization
data_log$developmental_stage <- factor(data_log$developmental_stage, levels = c("Larva", "Metamorph"))#Pour que l'ordre des facteurs soit larve puis Metamorph
ggplot(data_log, aes(y=PCD_ms, x=SVL_cm, colour=developmental_stage))+
  geom_point()+
  geom_smooth(method="lm")+ 
  labs(x = "SVL log10", y = "Mhd log10", title = "Maximum hyoid depression in regard to size")+
  stat_regline_equation(aes(label =  paste(..eq.label.., ..rr.label.., sep = "~~~~"), color = developmental_stage))
#PCD increases with size in larvae and decreases with size in metamorphs.

# Calculation of regressions by stage
regressions_stage <- data_log %>%
  group_by(developmental_stage) %>%          # separate by stage
  do(tidy(lm(PCD_ms ~ SVL_cm, data = .))) %>% # regression calculation
  filter(term == "SVL_cm")                     # keep only the slope
# Information recovery slope, intercept, p-value, R², 95% CI
regressions_PCD <- data_log %>%
  group_by(developmental_stage) %>%
  do({
    modele <- lm(PCD_ms ~ SVL_cm, data = .)
    coef <- coef(modele)
    slope <- coef["SVL_cm"]
    intercept <- coef["(Intercept)"]
    # Standard errors
    se_slope <- summary(modele)$coefficients["SVL_cm", "Std. Error"]
    se_intercept <- summary(modele)$coefficients["(Intercept)", "Std. Error"]
    # p-value et R²
    p_value <- summary(modele)$coefficients["SVL_cm", "Pr(>|t|)"]
    R2 <- summary(modele)$r.squared
    CI <- confint(modele, level = 0.95)["SVL_cm", ]
    # Build the Slope and Intercept columns in “value ± standard error” format.
    slope <- paste0(round(slope, 3), " ± ", round(se_slope, 3))
    intercept <- paste0(round(intercept, 3), " ± ", round(se_intercept, 3))
    
    data.frame(
      slope = slope,
      intercept = intercept,
      p_value = p_value,
      R2 = R2,
      CI_lower = CI[1],
      CI_upper = CI[2]
    )
  })

# Print
regressions_PCD
#developmental_stage slope          intercept           p_value    R2 CI_lower CI_upper
#Larva               0.801 ± 0.131  3.901 ± 0.154  0.0000000217 0.285    0.541     1.06   #significant pvalue
#Metamorph           -6.114 ± 0.909 17.492 ± 1.888 0.0000000235 0.496   -7.94     -4.28  #significant pvalue



###DhdE_ms#######################################################################


##fit the data to a mixed model with random effects for ind and taking into account the interaction
Model_DhdE <- lmer(DhdE_ms ~ developmental_stage*SVL_cm + (1 | ind), data = data_log, REML=FALSE)
summary(Model_DhdE)

##verification of residuals normality
ggqqplot(residuals(Model_DhdE))

##Type II ANCOVA
anova(Model_DhdE, type=2)
#Type II Analysis of Variance Table with Satterthwaite's method
#                           Sum Sq Mean Sq NumDF  DenDF F value    Pr(>F) 
#developmental_stage        4.2847  4.2847     1 18.844 24.3215 9.476e-05 ***
#SVL_cm                     0.3519  0.3519     1 17.462  1.9977 0.1751128
#developmental_stage:SVL_cm 3.6342  3.6342     1 18.469 20.6290 0.0002379 ***
#interaction significative 

##linear regression

#visualization
data_log$developmental_stage <- factor(data_log$developmental_stage, levels = c("Larva", "Metamorph"))#Pour que l'ordre des facteurs soit larve puis Metamorph
plot_DhdE<-ggplot(data_log, aes(y=DhdE_ms, x=SVL_cm, colour=developmental_stage))+
  geom_point()+
  geom_smooth(method="lm")+ 
  labs(x = "SVL log10", y = "DhdE", title = "Duration of hyoid elevation in regard to size")+
  stat_regline_equation(aes(label =  paste(..eq.label.., ..rr.label.., sep = "~~~~"), color = developmental_stage))+
  theme_minimal()
#DhdE increases with size in larvae and decreases rapidly with size in metamorphs.

# Calculation of regressions by stage
regressions_stage <- data_log %>%
  group_by(developmental_stage) %>%          # separate by stage
  do(tidy(lm(DhdE_ms ~ SVL_cm, data = .))) %>% # regression calculation
  filter(term == "SVL_cm")                     # keep only the slope
# Information recovery slope, intercept, p-value, R², 95% CI
regressions_DhdE <- data_log %>%
  group_by(developmental_stage) %>%
  do({
    modele <- lm(DhdE_ms ~ SVL_cm, data = .)
    coef <- coef(modele)
    slope <- coef["SVL_cm"]
    intercept <- coef["(Intercept)"]
    # Standard errors
    se_slope <- summary(modele)$coefficients["SVL_cm", "Std. Error"]
    se_intercept <- summary(modele)$coefficients["(Intercept)", "Std. Error"]
    # p-value et R²
    p_value <- summary(modele)$coefficients["SVL_cm", "Pr(>|t|)"]
    R2 <- summary(modele)$r.squared
    CI <- confint(modele, level = 0.95)["SVL_cm", ]
    # Build the Slope and Intercept columns in “value ± standard error” format.
    slope <- paste0(round(slope, 3), " ± ", round(se_slope, 3))
    intercept <- paste0(round(intercept, 3), " ± ", round(se_intercept, 3))
    
    data.frame(
      slope = slope,
      intercept = intercept,
      p_value = p_value,
      R2 = R2,
      CI_lower = CI[1],
      CI_upper = CI[2]
    )
  })

# Print
regressions_DhdE
#developmental_stage slope           intercept            p_value     R2 CI_lower CI_upper
#Larva               0.568 ± 0.186   3.863 ± 0.22   0.00303       0.0897    0.197    0.938    #significant pvalue
#Metamorph           -10.409 ± 1.474 25.585 ± 3.061 0.00000000733 0.520   -13.4     -7.44  #significant pvalue



###DG_ms#######################################################################


##fit the data to a mixed model with random effects for ind and taking into account the interaction
Model_DG <- lmer(DG_ms ~ developmental_stage*SVL_cm + (1 | ind), data = data_log, REML=FALSE)
summary(Model_DG)

##verification of residuals normality
ggqqplot(residuals(Model_DG))

##Type II ANCOVA
anova(Model_DG, type=2)
#Type II Analysis of Variance Table with Satterthwaite's method
#                            Sum Sq Mean Sq NumDF  DenDF F value    Pr(>F)
#developmental_stage        2.37224 2.37224     1 23.218 41.9483 1.252e-06 ***
#SVL_cm                     0.13138 0.13138     1 16.418  2.3233    0.1465
#developmental_stage:SVL_cm 2.31926 2.31926     1 21.249 41.0114 2.261e-06 ***
#interaction significative 

##linear regression

#visualization
data_log$developmental_stage <- factor(data_log$developmental_stage, levels = c("Larva", "Metamorph"))#Pour que l'ordre des facteurs soit larve puis Metamorph
plot_DG<-ggplot(data_log, aes(y=DG_ms, x=SVL_cm, colour=developmental_stage))+
  geom_point()+
  geom_smooth(method="lm")+ 
  labs(x = "SVL log10", y = "DG", title = "Duration of the gape in regard to size")+
  stat_regline_equation(aes(label =  paste(..eq.label.., ..rr.label.., sep = "~~~~"), color = developmental_stage))+
  theme_minimal()
#DG increases with size in larvae and decreases with size in metamorphs.

# Calculation of regressions by stage
regressions_stage <- data_log %>%
  group_by(developmental_stage) %>%          # separate by stage
  do(tidy(lm(DG_ms ~ SVL_cm, data = .))) %>% # regression calculation
  filter(term == "SVL_cm")                     # keep only the slope
# Information recovery slope, intercept, p-value, R², 95% CI
regressions_DG <- data_log %>%
  group_by(developmental_stage) %>%
  do({
    modele <- lm(DG_ms ~ SVL_cm, data = .)
    coef <- coef(modele)
    slope <- coef["SVL_cm"]
    intercept <- coef["(Intercept)"]
    # Standard errors
    se_slope <- summary(modele)$coefficients["SVL_cm", "Std. Error"]
    se_intercept <- summary(modele)$coefficients["(Intercept)", "Std. Error"]
    # p-value et R²
    p_value <- summary(modele)$coefficients["SVL_cm", "Pr(>|t|)"]
    R2 <- summary(modele)$r.squared
    CI <- confint(modele, level = 0.95)["SVL_cm", ]
    # Build the Slope and Intercept columns in “value ± standard error” format.
    slope <- paste0(round(slope, 3), " ± ", round(se_slope, 3))
    intercept <- paste0(round(intercept, 3), " ± ", round(se_intercept, 3))
    
    data.frame(
      slope = slope,
      intercept = intercept,
      p_value = p_value,
      R2 = R2,
      CI_lower = CI[1],
      CI_upper = CI[2]
    )
  })

# Print
regressions_DG
#developmental_stage slope          intercept      p_value    R2 CI_lower CI_upper
#Larva               1.26 ± 0.195   2.462 ± 0.23  4.65e- 9 0.307    0.873     1.65    #significant pvalue
#Metamorph           -2.642 ± 0.335 9.762 ± 0.696 4.37e-10 0.575   -3.32     -1.97  #significant pvalue




####FIGURES


#Figure S1

qq_small <- function(res) ggqqplot(res, size = 0.5, shape=1)
theme <- theme(
  plot.title = element_text(size = 9),
  axis.title.x = element_text(size = 8),
  axis.title.y = element_text(size = 8),
  axis.text.x  = element_text(size = 8),
  axis.text.y  = element_text(size = 8)
)

p1  <- qq_small(residuals(Model_MGA))  + ggtitle("Normal QQ Plot – MGA residuals") + theme
p2  <- qq_small(residuals(Model_TMG))  + ggtitle("Normal QQ Plot – TMG residuals") + theme
p3  <- qq_small(residuals(Model2_MG))  + ggtitle("Normal QQ Plot – MG residuals") + theme
p4  <- qq_small(residuals(Model_JCD))  + ggtitle("Normal QQ Plot – JCD residuals") + theme
p5  <- qq_small(residuals(Model_DG))   + ggtitle("Normal QQ Plot – DG residuals") + theme
p6  <- qq_small(residuals(Model_MHA))  + ggtitle("Normal QQ Plot – MHA residuals") + theme
p7  <- qq_small(residuals(Model2_Mhd)) + ggtitle("Normal QQ Plot – Mhd residuals") + theme
p8  <- qq_small(residuals(Model_TMhd)) + ggtitle("Normal QQ Plot – TMhd residuals") + theme
p9  <- qq_small(residuals(Model_DhdE)) + ggtitle("Normal QQ Plot – DhdE residuals") + theme
p10 <- qq_small(residuals(Model_PCD))  + ggtitle("Normal QQ Plot – PCD residuals") + theme

# Afficher sur deux colonnes et quatre lignes
ggarrange(
  p1, p2,
  p3, p4,
  p5, p6,
  p7, p8,
  p9, p10,
  ncol = 2, nrow = 5
)


#Figure 2 #########################################################

# uniformization of the style
style_small <- theme_minimal() +
  theme(
    legend.position = "none",
    plot.title = element_text(size = 9),
    axis.title.x = element_text(size = 8),
    axis.title.y = element_text(size = 8),
    axis.text.x  = element_text(size = 8),
    axis.text.y  = element_text(size = 8)
  )


# Graphs
plot_MG <- ggplot(data_log, aes(y = MG_cm, x = SVL_cm)) +
  geom_point(aes(color = developmental_stage), size = 0.5) +
  geom_smooth(method = "lm", color = "darkgrey", se = TRUE) +
  labs(x = "SVL log10",y = "MG log10",title = "Maximum gape distance in regard to size") +
  stat_regline_equation(aes(label = paste(..eq.label.., ..rr.label.., sep = "~~~~")), color = "black", size = 2.8) +
  style_small

plot_MGA <- ggplot(data_log, aes(y = MGA_degree, x = SVL_cm, colour = developmental_stage)) +
  geom_point(size = 0.5) +
  geom_smooth(method = "lm", se = TRUE) +
  labs(x = "SVL log10", y = "MGA log10", title = "Maximum gape angle in regard to size") +
  stat_regline_equation(aes(label =  paste(..eq.label.., ..rr.label.., sep = "~~~~"), color = developmental_stage), size = 2.8) +
  style_small

plot_TMG <- ggplot(data_log, aes(y = TMG_ms, x = SVL_cm, colour = developmental_stage)) +
  geom_point(size = 0.5) +
  geom_smooth(method = "lm", se = TRUE) +
  labs(x = "SVL log10", y = "TMG log10", title = "Time to maximum gape in regard to size") +
  stat_regline_equation(aes(label =  paste(..eq.label.., ..rr.label.., sep = "~~~~"), color = developmental_stage), size = 2.8) +
  style_small

plot_JCD <- ggplot(data_log, aes(y = JCD_ms, x = SVL_cm, colour = developmental_stage)) +
  geom_point(size = 0.5) +
  geom_smooth(method = "lm", se = TRUE) +
  labs(x = "SVL log10", y = "JCD log10", title = "Jaw closing duration in regard to size") +
  stat_regline_equation(aes(label =  paste(..eq.label.., ..rr.label.., sep = "~~~~"), color = developmental_stage), size = 2.8) +
  style_small

plot_DG <- ggplot(data_log, aes(y = DG_ms, x = SVL_cm, colour = developmental_stage)) +
  geom_point(size = 0.5) +
  geom_smooth(method = "lm", se = TRUE) +
  labs(x = "SVL log10", y = "DG log10", title = "Duration of the gape in regard to size") +
  stat_regline_equation(aes(label =  paste(..eq.label.., ..rr.label.., sep = "~~~~"), color = developmental_stage), size = 2.8) +
  style_small

plot_MHA <- ggplot(data_log, aes(y = MHA_degree, x = SVL_cm, colour = developmental_stage)) +
  geom_point(size = 0.5) +
  geom_smooth(method = "lm", se = TRUE) +
  labs(x = "SVL log10", y = "MHA log10", title = "Maximum head angle in regard to size") +
  stat_regline_equation(aes(label =  paste(..eq.label.., ..rr.label.., sep = "~~~~"), color = developmental_stage), size = 2.8) +
  style_small

plot_Mhd <- ggplot(data_log, aes(y = Mhd_cm, x = SVL_cm)) +
  geom_point(aes(color = developmental_stage), size = 0.5) +
  geom_smooth(method = "lm", color = "darkgrey", se = TRUE) +
  labs(x = "SVL log10",y = "Mhd log10",title = "Maximum hyoid depression in regard to size") +
  stat_regline_equation(aes(label = paste(..eq.label.., ..rr.label.., sep = "~~~~")), color = "black", size = 2.8) +
  style_small

plot_TMhd <- ggplot(data_log, aes(y = TMhd_ms, x = SVL_cm, colour = developmental_stage)) +
  geom_point(size = 0.5) +
  geom_smooth(method = "lm", se = TRUE) +
  labs(x = "SVL log10", y = "TMhd log10", title = "Time to maximum hyoid depression in regard to size") +
  stat_regline_equation(aes(label =  paste(..eq.label.., ..rr.label.., sep = "~~~~"), color = developmental_stage), size = 2.8) +
  style_small

plot_DhdE <- ggplot(data_log, aes(y = DhdE_ms, x = SVL_cm, colour = developmental_stage)) +
  geom_point(size = 0.5) +
  geom_smooth(method = "lm", se = TRUE) +
  labs(x = "SVL log10", y = "DhdE log10", title = "Duration of hyoid elevation in regard to size") +
  stat_regline_equation(aes(label =  paste(..eq.label.., ..rr.label.., sep = "~~~~"), color = developmental_stage), size = 2.8) +
  style_small

plot_PCD <- ggplot(data_log, aes(y = PCD_ms, x = SVL_cm, colour = developmental_stage)) +
  geom_point(size = 0.5) +
  geom_smooth(method = "lm", se = TRUE) +
  labs(x = "SVL log10", y = "PCD log10", title = "Cycle duration in regard to size") +
  stat_regline_equation(aes(label =  paste(..eq.label.., ..rr.label.., sep = "~~~~"), color = developmental_stage), size = 2.8) +
  style_small

# Arrangement final
library(gridExtra)
grid.arrange(
  plot_MGA, plot_MHA,
  plot_MG, plot_TMG,
  plot_Mhd, plot_TMhd,
  plot_JCD, plot_DG,
  plot_DhdE, plot_PCD,
  ncol = 2, nrow = 5
)




