##################      --- SCRIPT PLEURODELES WALTL ---      ################## 
#                                                                              #
################################################################################



########################
#Data preparation
########################



### LIBRARY NEEDED

# List of necessary packages
packages <- c("readxl", "lmerTest", "ggpubr", "rstatix","ggeffects", "emmeans")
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
library(ggeffects)#for predicted slope of LMM from ggeffect package
library(emmeans)
library(patchwork)#for figure 1
library(cowplot)#to get figure legend



### OPENING THE DATA Table_S1.xlsx available in the supplementary data of the paper

data_initial<-read_excel(file.choose()) 



### TRANSFORMATION OF NUMERICAL DATA IN log10

data_log <- data_initial # copie
numeric_cols <- sapply(data_initial, is.numeric)  # detects column with numerical data
data_log[numeric_cols] <- log10(data_initial[numeric_cols])#transforms in decadic logarithm

data_log$Stage_ID <- as.factor(data_log$Stage_ID)
data_log$Biological_ID <- as.factor(data_log$Biological_ID)



############################################
#STATISTICAL ANALYSIS VARIABLE PER VARIABLE
############################################



###MGA_degree###################################################################



##fit the data to a mixed model with two random effects and taking into account the interaction
Model_MGA <- lmer(MGA_degree ~ developmental_stage*SVL_cm + (1 | Stage_ID)+(1 | Biological_ID), 
                  data = data_log, REML=FALSE)

##verification of residuals normality
ggqqplot(residuals(Model_MGA))

##summary model and effect size
summary(Model_MGA)#default is satterthwaite method for degree of freedom. Can't go kenward

sjPlot::plot_model(
  Model_MGA,
  show.values = TRUE,
  show.p = TRUE,
  p.val = "satterthwaite"
)#Formatted plot of effect sizes:

sjPlot::tab_model(
  Model_MGA,
  df.method = "satterthwaite"
)#creates nice tables of model summary outputs



##type II ANCOVA
anova(Model_MGA, type=2)
#Type II Analysis of Variance Table with Satterthwaite's method
#                             Sum Sq  Mean Sq NumDF  DenDF F value  Pr(>F)  
#developmental_stage        0.065011 0.065011     1 19.208  6.8321 0.01697 *
#SVL_cm                     0.019426 0.019426     1 15.566  2.0415 0.17282  
#developmental_stage:SVL_cm 0.061777 0.061777     1 18.323  6.4923 0.02000 *
#significant interaction



##Equations

#slope
slopes_MGA <- emtrends(Model_MGA, ~ developmental_stage, var = "SVL_cm", lmer.df = "satterthwaite")
summary(slopes_MGA, infer = TRUE)
#developmental_stage SVL_cm.trend    SE   df lower.CL upper.CL t.ratio p.value
#Larva                      0.198 0.359 15.3   -0.566    0.961   0.551  0.5895 NS
#Metamorph                  2.056 0.635 19.5    0.729    3.384   3.237  0.0042 *
#Degrees-of-freedom method: satterthwaite
#Confidence level used: 0.95 

#intercept
emmeans(Model_MGA,
        ~ developmental_stage,
        at = list(SVL_cm = 0), lmer.df = "satterthwaite")
#developmental_stage  emmean    SE   df lower.CL upper.CL
#Larva                1.3709 0.125 15.4     1.10     1.64
#Metamorph           -0.0674 0.536 19.4    -1.19     1.05
#Degrees-of-freedom method: satterthwaite
#Confidence level used: 0.95 



#Linear_regression of predicted slopes with raw data using ggpredict

#visualization
pred_MGA <- ggpredict(Model_MGA, terms = c("SVL_cm", "developmental_stage"))#x= SVL_cm

#to restrict the predicted linear regression to the observed range of body sizes within each developmental stage.
bounds <- data_log %>%
  group_by(developmental_stage) %>%
  summarise(
    xmin = min(SVL_cm),
    xmax = max(SVL_cm)
  )
restrict_pred_MGA <- pred_MGA %>%
  left_join(bounds, by = c("group" = "developmental_stage")) %>%
  filter(x >= xmin & x <= xmax)

#shape for each biological individual
shapes <- c(0, 1, 2, 3, 4, 5, 6, 8, 15, 16, 17, 18, 7, 9, 10)

regression_MGA<-ggplot() +
  geom_point(data = data_log,
             aes(x = SVL_cm, y = MGA_degree,
                 color = developmental_stage,
                 shape = Biological_ID),
             alpha = 0.8, size = 2.5) +
  
  geom_line(data = restrict_pred_MGA,
            aes(x = x, y = predicted, color = group),
            size = 1.2) +
  
  geom_ribbon(data = restrict_pred_MGA,
              aes(x = x, ymin = conf.low, ymax = conf.high, fill = group),
              alpha = 0.2) +
  
  scale_color_manual(values = c("Larva" = "#8B3A3A",
                                "Metamorph" = "#0072B2")) +
  
  scale_fill_manual(values = c("Larva" = "#8B3A3A",
                               "Metamorph" = "#0072B2")) +
  
  scale_shape_manual(values = shapes) +
  
  labs(x = "SVL log10",y = "MGA log10",title = "Maximum gape angle (MGA) relative to size") +
  
  theme_classic()
regression_MGA




###TMG_ms###################################################################



##fit the data to a mixed model with two random effects and taking into account the interaction
Model_TMG <- lmer(TMG_ms ~ developmental_stage*SVL_cm +  (1 | Stage_ID) + (1 | Biological_ID), data = data_log, REML=FALSE)

##verification of residuals normality
ggqqplot(residuals(Model_TMG))

##summary model and effect size
summary(Model_TMG)#default is satterthwaite method for degree of freedom. Can't go kenward

sjPlot::plot_model(
  Model_TMG,
  show.values = TRUE,
  show.p = TRUE,
  p.val = "satterthwaite"
)#Formatted plot of effect sizes:

sjPlot::tab_model(
  Model_TMG,
  df.method = "satterthwaite"
)#creates nice tables of model summary outputs



##type II ANCOVA
anova(Model_TMG, type=2)
#Type II Analysis of Variance Table with Satterthwaite's method
#                            Sum Sq Mean Sq NumDF  DenDF F value    Pr(>F)    
#developmental_stage        0.36150 0.36150     1 30.478  38.905 6.725e-07 ***
#SVL_cm                     0.11914 0.11914     1 14.216  12.823  0.002945 ** 
#developmental_stage:SVL_cm 0.34248 0.34248     1 20.848  36.859 5.191e-06 ***
#l'interaction est significative 



##Equations

#slopes
slopes_TMG <- emtrends(Model_TMG, ~ developmental_stage, var = "SVL_cm", lmer.df = "satterthwaite")
#As the interaction term between SVL and developmental stage is significant,emtrends() permits to estimate and compare the trends which are depending on the developmental stage 
summary(slopes_TMG, infer = TRUE)
#developmental_stage SVL_cm.trend    SE   df lower.CL upper.CL t.ratio p.value
#Larva                       1.00 0.201 12.2    0.567    1.442   4.996  0.0003 *
#Metamorph                  -1.67 0.373 33.0   -2.429   -0.912  -4.481 <0.0001 *              
#Degrees-of-freedom method: satterthwaite
#Confidence level used: 0.95 

#intercepts
emmeans(Model_TMG,
        ~ developmental_stage,
        at = list(SVL_cm = 0), lmer.df = "satterthwaite")
#developmental_stage emmean     SE   df lower.CL upper.CL
#Larva                0.872 0.0704 12.5    0.719     1.02
#Metamorph            2.886 0.3130 34.3    2.250     3.52           
#Degrees-of-freedom method: satterthwaite
#Confidence level used: 0.95 



##Linear_regression of predicted slopes with raw data using ggpredict

#visualization
pred_TMG <- ggpredict(Model_TMG, terms = c("SVL_cm", "developmental_stage"))#x= SVL_cm

#to restrict the predicted linear regression to the observed range of body sizes within each developmental stage.
bounds <- data_log %>%
  group_by(developmental_stage) %>%
  summarise(
    xmin = min(SVL_cm),
    xmax = max(SVL_cm)
  )
restrict_pred_TMG <- pred_TMG %>%
  left_join(bounds, by = c("group" = "developmental_stage")) %>%
  filter(x >= xmin & x <= xmax)

#shape for each individual
shapes <- c(0, 1, 2, 3, 4, 5, 6, 8, 15, 16, 17, 18, 7, 9, 10)

regression_TMG<-ggplot() +
  geom_point(data = data_log,
             aes(x = SVL_cm, y = TMG_ms,
                 color = developmental_stage,
                 shape = Biological_ID),
             alpha = 0.8, size = 2.5) +
  
  geom_line(data = restrict_pred_TMG,
            aes(x = x, y = predicted, color = group),
            size = 1.2) +
  
  geom_ribbon(data = restrict_pred_TMG,
              aes(x = x, ymin = conf.low, ymax = conf.high, fill = group),
              alpha = 0.2) +
  
  scale_color_manual(values = c("Larva" = "#8B3A3A",
                                "Metamorph" = "#0072B2")) +
  
  scale_fill_manual(values = c("Larva" = "#8B3A3A",
                               "Metamorph" = "#0072B2")) +
  
  scale_shape_manual(values = shapes) +
  
  labs(x = "SVL log10",y = "TMG log10",title = "Time to maximum gape (TMG) relative to size") +
  
  theme_classic()

regression_TMG



###MG_cm###################################################################


##fit the data to a mixed model with two random effects and taking into account the interaction
Model_MG <- lmer(MG_cm ~ developmental_stage*SVL_cm + (1 | Stage_ID)+(1 | Biological_ID), data = data_log, REML=FALSE)

##verification of residuals normality
ggqqplot(residuals(Model_MG))

##summary model and effect size
summary(Model_MG)#default is satterthwaite method for degree of freedom. Can't go kenward
#AIC= -201.9  et BIC=-181.1

sjPlot::plot_model(
  Model_MG,
  show.values = TRUE,
  show.p = TRUE,
  p.val = "satterthwaite"
)#Formatted plot of effect sizes:

sjPlot::tab_model(
  Model_MG,
  df.method = "satterthwaite"
)#creates nice tables of model summary outputs



##type II ANCOVA
anova(Model_MG, type=2)
#Type II Analysis of Variance Table with Satterthwaite's method
#                             Sum Sq  Mean Sq NumDF  DenDF F value    Pr(>F)    
#developmental_stage        0.024682 0.024682     1 20.371  2.2090 0.1525208    
#SVL_cm                     0.246885 0.246885     1 13.308 22.0959 0.0003897 ***
#developmental_stage:SVL_cm 0.020262 0.020262     1 18.591  1.8134 0.1942855 
#interaction isn't significant



##fit the data to a mixed model with two random effects and without the interaction
Model2_MG <- lmer(MG_cm ~ developmental_stage + SVL_cm + (1 | Stage_ID)+(1 | Biological_ID), data = data_log, REML=FALSE)
summary(Model2_MG)
# AIC=-202.3  BIC= -184.6 slightly better than previous model

##verification of residuals normality
ggqqplot(residuals(Model2_MG))

sjPlot::plot_model(
  Model2_MG,
  show.values = TRUE,
  show.p = TRUE,
  p.val = "satterthwaite"
)#Formatted plot of effect sizes:

sjPlot::tab_model(
  Model2_MG,
  df.method = "satterthwaite"
)#creates nice tables of model summary outputs



##type II ANCOVA
anova(Model2_MG, type=2)
#Type II Analysis of Variance Table with Satterthwaite's method
#                      Sum Sq  Mean Sq NumDF  DenDF F value   Pr(>F)    
#developmental_stage 0.004335 0.004335     1 13.724  0.3891 0.543003    
#SVL_cm              0.203764 0.203764     1 14.858 18.2878 0.000676 ***
#only size impact



##Equation

#slope
slopes2_MG <- emtrends(Model2_MG, ~ 1, var = "SVL_cm", lmer.df = "satterthwaite")
summary(slopes2_MG, infer = TRUE)
#1       SVL_cm.trend    SE   df lower.CL upper.CL t.ratio p.value
#overall        0.967 0.226 14.9    0.485     1.45   4.276  0.0007 *
#Results are averaged over the levels of: developmental_stage
#Degrees-of-freedom method: satterthwaite
#Confidence level used: 0.95 

#intercept
emmeans(Model2_MG,
        ~ 1,
        at = list(SVL_cm = 0), lmer.df = "satterthwaite")
#1       emmean    SE df lower.CL upper.CL
#overall   -1.1 0.135 15    -1.38    -0.81
#Results are averaged over the levels of: developmental_stage 
#Degrees-of-freedom method: satterthwaite
#Confidence level used: 0.95



##Linear_regression of predicted slopes with raw data using ggpredict

#visualization
pred2_MG <- ggpredict(Model2_MG, terms = "SVL_cm")
pred2_MG <- pred2_MG[order(pred2_MG$x), ]

#shape for each individual
shapes <- c(0, 1, 2, 3, 4, 5, 6, 8, 15, 16, 17, 18, 7, 9, 10)

regression2_MG<-ggplot() +
  geom_point(data = data_log,
             aes(x = SVL_cm, y = MG_cm,
                 color = developmental_stage,
                 shape = Biological_ID),
             alpha = 0.8, size = 2.5) +
  
  geom_line(data = pred2_MG,
            aes(x = x, y = predicted),
            color = "black",
            size = 1.2) +
  
  geom_ribbon(data = pred2_MG,
              aes(x = x, ymin = conf.low, ymax = conf.high),
              fill = "grey80",
              alpha = 0.5) +
  
  scale_color_manual(values = c("Larva" = "#8B3A3A",
                                "Metamorph" = "#0072B2")) +
  
  scale_shape_manual(values = shapes) +
  
  labs(x = "SVL log10",y = "MG log10",title = "Maximum gape distance (MG) relative to size") +
  
  theme_classic()

regression2_MG



###JCD_ms###################################################################


##fit the data to a mixed model with two random effects and taking into account the interaction
Model_JCD <- lmer(JCD_ms ~ developmental_stage*SVL_cm + (1 | Stage_ID)+(1 | Biological_ID), data = data_log, REML=FALSE)


##verification of residuals normality
ggqqplot(residuals(Model_JCD))


##summary model and effect size
summary(Model_JCD)#default is satterthwaite method for degree of freedom. Can't go kenward

sjPlot::plot_model(
  Model_JCD,
  show.values = TRUE,
  show.p = TRUE,
  p.val = "satterthwaite"
)#Formatted plot of effect sizes:

sjPlot::tab_model(
  Model_JCD,
  df.method = "satterthwaite"
)#creates nice tables of model summary outputs


##type II ANCOVA
anova(Model_JCD, type=2)
#Type II Analysis of Variance Table with Satterthwaite's method
#                            Sum Sq Mean Sq NumDF  DenDF F value    Pr(>F)    
#developmental_stage        0.61896 0.61896     1 25.547 32.6314 5.526e-06 ***
#SVL_cm                     0.02103 0.02103     1 15.754  1.1084    0.3083    
#developmental_stage:SVL_cm 0.63742 0.63742     1 23.026 33.6044 6.585e-06 ***
#significant interaction



##Equations

#slopes
slopes_JCD <- emtrends(Model_JCD, ~ developmental_stage, var = "SVL_cm", lmer.df = "satterthwaite")
#As the interaction term between SVL and developmental stage is significant,emtrends() permits to estimate and compare the trends which are depending on the developmental stage 
summary(slopes_JCD, infer = TRUE)
#developmental_stage SVL_cm.trend    SE   df lower.CL upper.CL t.ratio p.value
#Larva                       0.81 0.297 15.1    0.177     1.44   2.726  0.0156 *
#Metamorph                  -2.95 0.577 26.1   -4.136    -1.77  -5.116 <0.0001 *
#Degrees-of-freedom method: satterthwaite
#Confidence level used: 0.95 

#intercepts
emmeans(Model_JCD,
        ~ developmental_stage,
        at = list(SVL_cm = 0), lmer.df = "satterthwaite")
#developmental_stage emmean    SE   df lower.CL upper.CL
#Larva                 1.24 0.104 15.3     1.02     1.46
#Metamorph             4.08 0.487 26.2     3.09     5.08
#Degrees-of-freedom method: satterthwaite
#Confidence level used: 0.95


##Linear_regression of predicted slopes with raw data using ggpredict

#visualization
pred_JCD <- ggpredict(Model_JCD, terms = c("SVL_cm", "developmental_stage"))#x= SVL_cm

#to restrict the predicted linear regression to the observed range of body sizes within each developmental stage.
bounds <- data_log %>%
  group_by(developmental_stage) %>%
  summarise(
    xmin = min(SVL_cm),
    xmax = max(SVL_cm)
  )
restricted_pred_JCD <- pred_JCD %>%
  left_join(bounds, by = c("group" = "developmental_stage")) %>%
  filter(x >= xmin & x <= xmax)

#shape for each individual
shapes <- c(0, 1, 2, 3, 4, 5, 6, 8, 15, 16, 17, 18, 7, 9, 10, 11, 12, 13, 14)

regression_JCD<-ggplot() +
  geom_point(data = data_log,
             aes(x = SVL_cm, y = JCD_ms,
                 color = developmental_stage,
                 shape = Biological_ID),
             alpha = 0.8, size = 2.5) +
  
  geom_line(data = restricted_pred_JCD,
            aes(x = x, y = predicted, color = group),
            size = 1.2) +
  
  geom_ribbon(data = restricted_pred_JCD,
              aes(x = x, ymin = conf.low, ymax = conf.high, fill = group),
              alpha = 0.2) +
  
  scale_color_manual(values = c("Larva" = "#8B3A3A",
                                "Metamorph" = "#0072B2")) +
  
  scale_fill_manual(values = c("Larva" = "#8B3A3A",
                               "Metamorph" = "#0072B2")) +
  
  scale_shape_manual(values = shapes) +
  
  labs(x = "SVL log10",y = "JCD log10",title = "Jaw closing duration (JCD) relative to size") +
  
  theme_classic()
regression_JCD



###MHA_degree###################################################################



data_MHA <- data_initial[, c("developmental_stage","Stage_ID", "Biological_ID", "SVL_cm", "MHA_degree")]
data_log1p_MHA<- data_MHA
numeric_cols <- sapply(data_MHA, is.numeric)  # detects column with numerical data
data_log1p_MHA[numeric_cols] <- log1p(data_MHA[numeric_cols])#We use the log1p because there is a zero value

data_log1p_MHA$Stage_ID <- as.factor(data_log1p_MHA$Stage_ID)
data_log1p_MHA$Biological_ID <- as.factor(data_log1p_MHA$Biological_ID)

  
 
##fit the data to a mixed model with two random effects and taking into account the interaction
Model_MHA <- lmer(MHA_degree ~ developmental_stage*SVL_cm + (1 | Stage_ID)+(1 | Biological_ID), data = data_log1p_MHA, REML=FALSE)

##verification of residuals normality
ggqqplot(residuals(Model_MHA))

##summary model and effect size
summary(Model_MHA)#default is satterthwaite method for degree of freedom. Can't go kenward

sjPlot::plot_model(
  Model_MHA,
  show.values = TRUE,
  show.p = TRUE,
  p.val = "satterthwaite"
)#Formatted plot of effect sizes:

sjPlot::tab_model(
  Model_MHA,
  df.method = "satterthwaite"
)#creates nice tables of model summary outputs


##type II ANCOVA
anova(Model_MHA, type=2)
#Type II Analysis of Variance Table with Satterthwaite's method
#                           Sum Sq Mean Sq NumDF  DenDF F value  Pr(>F)  
#developmental_stage        3.1878  3.1878     1 25.800  6.9794 0.01382 *
#SVL_cm                     0.1892  0.1892     1 10.842  0.4143 0.53316  
#developmental_stage:SVL_cm 3.4528  3.4528     1 18.167  7.5594 0.01311 *
#significant interaction


##Equations

#slopes
slopes_MHA <- emtrends(Model_MHA, ~ developmental_stage, var = "SVL_cm", lmer.df = "satterthwaite")
#As the interaction term between SVL and developmental stage is significant,emtrends() permits to estimate and compare the trends which are depending on the developmental stage 
summary(slopes_MHA, infer = TRUE)
# developmental_stage SVL_cm.trend    SE    df lower.CL upper.CL t.ratio p.value
#Larva                      0.881 0.501  7.87   -0.277    2.040   1.759  0.1172 NS
#Metamorph                 -2.117 0.963 31.38   -4.080   -0.154  -2.199  0.0354 *

#intercepts
emmeans(Model_MHA,
        ~ developmental_stage,
        at = list(SVL_cm = 0), lmer.df = "satterthwaite")
#developmental_stage emmean    SE    df lower.CL upper.CL
#Larva                 1.06 0.589  8.09   -0.297     2.42
#Metamorph             6.58 2.000 32.14    2.505    10.66



##Linear_regression of predicted slopes with raw data using ggpredict

#visualization
pred_MHA <- ggpredict(Model_MHA, terms = c("SVL_cm", "developmental_stage"))#x= SVL_cm

#to restrict the predicted linear regression to the observed range of body sizes within each developmental stage.
bounds <- data_log1p_MHA %>%
  group_by(developmental_stage) %>%
  summarise(
    xmin = min(SVL_cm),
    xmax = max(SVL_cm)
  )
restricted_pred_MHA <- pred_MHA %>%
  left_join(bounds, by = c("group" = "developmental_stage")) %>%
  filter(x >= xmin & x <= xmax)

#shape des points en fonction de l'individus
shapes <- c(0, 1, 2, 3, 4, 5, 6, 8, 15, 16, 17, 18, 7, 9, 10)

regression_MHA<-ggplot() +
  geom_point(data = data_log1p_MHA,
             aes(x = SVL_cm, y = MHA_degree,
                 color = developmental_stage,
                 shape = Biological_ID),
             alpha = 0.8, size = 2.5) +
  
  geom_line(data = restricted_pred_MHA,
            aes(x = x, y = predicted, color = group),
            size = 1.2) +
  
  geom_ribbon(data = restricted_pred_MHA,
              aes(x = x, ymin = conf.low, ymax = conf.high, fill = group),
              alpha = 0.2) +
  
  scale_color_manual(values = c("Larva" = "#8B3A3A",
                                "Metamorph" = "#0072B2")) +
  
  scale_fill_manual(values = c("Larva" = "#8B3A3A",
                               "Metamorph" = "#0072B2")) +
  
  scale_shape_manual(values = shapes) +
  
  labs(x = "SVL log1p",y = "MHA log1p",title = "Maximum head angle (MHA) relative to size") +
  
  theme_classic()
regression_MHA



###Mhd_cm###################################################################



##fit the data to a mixed model with two random effects and taking into account the interaction
Model_Mhd <- lmer(Mhd_cm ~ developmental_stage*SVL_cm + (1 | Stage_ID)+(1 | Biological_ID), data = data_log, REML=FALSE)

##verification of residuals normality
ggqqplot(residuals(Model_Mhd))

##summary model and effect size
summary(Model_Mhd)#default is satterthwaite method for degree of freedom. Can't go kenward
#AIC=-311.9 BIC=-291.2

sjPlot::plot_model(
  Model_Mhd,
  show.values = TRUE,
  show.p = TRUE,
  p.val = "satterthwaite"
)#Formatted plot of effect sizes:

sjPlot::tab_model(
  Model_Mhd,
  df.method = "satterthwaite"
)#creates nice tables of model summary outputs



##Type II ANCOVA
anova(Model_Mhd, type=2)
#Type II Analysis of Variance Table with Satterthwaite's method
#                             Sum Sq  Mean Sq NumDF  DenDF F value  Pr(>F)  
#developmental_stage        0.029016 0.029016     1 31.357  6.3850 0.01676 *
#SVL_cm                     0.027007 0.027007     1 22.999  5.9430 0.02292 *
#developmental_stage:SVL_cm 0.019054 0.019054     1 23.745  4.1929 0.05181 
# no interaction



##fit the data to a mixed model with two random effects and without the interaction
Model2_Mhd <- lmer(Mhd_cm ~ developmental_stage + SVL_cm + (1 | Stage_ID)+(1 | Biological_ID), data = data_log, REML=FALSE)
summary(Model2_Mhd)
# AIC=-310.5  BIC=-292.7   slightly better than previous model

##verification of residuals normality
ggqqplot(residuals(Model2_Mhd))

sjPlot::plot_model(
  Model2_Mhd,
  show.values = TRUE,
  show.p = TRUE,
  p.val = "satterthwaite"
)#Formatted plot of effect sizes:

sjPlot::tab_model(
  Model2_Mhd,
  df.method = "satterthwaite"
)#creates nice tables of model summary outputs



##type II ANCOVA
anova(Model2_Mhd, type=2)
#Type II Analysis of Variance Table with Satterthwaite's method
#                       Sum Sq   Mean Sq NumDF  DenDF F value  Pr(>F)  
#developmental_stage 0.0204611 0.0204611     1 62.219  4.5542 0.03679 *
#SVL_cm              0.0090188 0.0090188     1 53.216  2.0074 0.16236
#develpmental stage impact



##Equations

#slopes
slopes2_Mhd <- emtrends(Model2_Mhd, ~ developmental_stage, var = "SVL_cm", lmer.df = "satterthwaite")
#As the interaction term between SVL and developmental stage is significant,emtrends() permits to estimate and compare the trends which are depending on the developmental stage 
summary(slopes2_Mhd, infer = TRUE)
#developmental_stage SVL_cm.trend    SE   df lower.CL upper.CL t.ratio p.value
#Larva                      0.318 0.224 53.2   -0.132    0.767   1.417  0.1624 NS
#Metamorph                  0.318 0.224 53.2   -0.132    0.767   1.417  0.1624 NS
#Degrees-of-freedom method: satterthwaite
#Confidence level used: 0.95 

#intercepts
emmeans(Model2_Mhd,
        ~ developmental_stage,
        at = list(SVL_cm = 0), lmer.df = "satterthwaite")
#developmental_stage emmean     SE   df lower.CL upper.CL
#Larva               -0.621 0.0876 42.4   -0.798  -0.4441
#Metamorph           -0.402 0.1860 52.8   -0.775  -0.0293
#Degrees-of-freedom method: satterthwaite
#Confidence level used: 0.95 



##Linear_regression of predicted slopes with raw data using ggpredict

#visualization
pred2_Mhd <- ggpredict(Model2_Mhd, terms = c("SVL_cm", "developmental_stage"))#x= SVL_cm

#to restrict the predicted linear regression to the observed range of body sizes within each developmental stage.
bounds <- data_log %>%
  group_by(developmental_stage) %>%
  summarise(
    xmin = min(SVL_cm),
    xmax = max(SVL_cm)
  )
restricted_pred2_Mhd <- pred2_Mhd %>%
  left_join(bounds, by = c("group" = "developmental_stage")) %>%
  filter(x >= xmin & x <= xmax)

#shape des points en fonction de l'individus
shapes <- c(0, 1, 2, 3, 4, 5, 6, 8, 15, 16, 17, 18, 7, 9, 10)

regression2_Mhd<-ggplot() +
  geom_point(data = data_log,
             aes(x = SVL_cm, y = Mhd_cm,
                 color = developmental_stage,
                 shape = Biological_ID),
             alpha = 0.8, size = 2.5) +
  
  geom_line(data = restricted_pred2_Mhd,
            aes(x = x, y = predicted, color = group),
            size = 1.2) +
  
  geom_ribbon(data = restricted_pred2_Mhd,
              aes(x = x, ymin = conf.low, ymax = conf.high, fill = group),
              alpha = 0.2) +
  
  scale_color_manual(values = c("Larva" = "#8B3A3A",
                                "Metamorph" = "#0072B2")) +
  
  scale_fill_manual(values = c("Larva" = "#8B3A3A",
                               "Metamorph" = "#0072B2")) +
  
  scale_shape_manual(values = shapes) +
  
  labs(x = "SVL log10",y = "Mhd log10",title = "Maximum hyoid depression (Mhd) relative to size") +
  
  theme_classic()
regression2_Mhd



###TMhd_ms###################################################################



##fit the data to a mixed model with two random effects and taking into account the interaction
Model_TMhd <- lmer(TMhd_ms ~ developmental_stage*SVL_cm + (1 | Stage_ID)+(1 | Biological_ID), data = data_log, REML=FALSE)

##verification of residuals normality
ggqqplot(residuals(Model_TMhd))

##summary model and effect size
summary(Model_TMhd)#default is satterthwaite method for degree of freedom. Can't go kenward

sjPlot::plot_model(
  Model_TMhd,
  show.values = TRUE,
  show.p = TRUE,
  p.val = "satterthwaite"
)#Formatted plot of effect sizes:

sjPlot::tab_model(
  Model_TMhd,
  df.method = "satterthwaite"
)#creates nice tables of model summary outputs


##type II ANCOVA
anova(Model_TMhd, type=2)
#Type II Analysis of Variance Table with Satterthwaite's method
#                             Sum Sq  Mean Sq NumDF  DenDF F value    Pr(>F)    
#developmental_stage        0.272328 0.272328     1 20.726 25.8651 5.087e-05 ***
#SVL_cm                     0.052416 0.052416     1 14.368  4.9783   0.04208 *  
#developmental_stage:SVL_cm 0.271595 0.271595     1 18.980 25.7954 6.688e-05 ***
#interaction


##Equations

#Slopes
slopes_TMhd <- emtrends(Model_TMhd, ~ developmental_stage, var = "SVL_cm", lmer.df = "satterthwaite")
#As the interaction term between SVL and developmental stage is significant,emtrends() permits to estimate and compare the trends which are depending on the developmental stage 
summary(slopes_TMhd, infer = TRUE)
#developmental_stage SVL_cm.trend    SE   df lower.CL upper.CL t.ratio p.value
#Larva                       0.93 0.268 13.6    0.353    1.506   3.468  0.0039 *
#Metamorph                  -1.96 0.481 21.1   -2.957   -0.958  -4.073  0.0005 *
#Degrees-of-freedom method: satterthwaite
#Confidence level used: 0.95 

#Intercepts
emmeans(Model_TMhd,
        ~ developmental_stage,
        at = list(SVL_cm = 0), lmer.df = "satterthwaite")
#developmental_stage emmean     SE   df lower.CL upper.CL
#Larva                 1.18 0.0937 13.8    0.978     1.38
#Metamorph             3.30 0.4040 20.9    2.458     4.14
#Degrees-of-freedom method: satterthwaite
#Confidence level used: 0.95 

##Linear_regression of predicted slopes with raw data using ggpredict

#visualization
pred_TMhd <- ggpredict(Model_TMhd, terms = c("SVL_cm", "developmental_stage"))#x= SVL_cm

#to restrict the predicted linear regression to the observed range of body sizes within each developmental stage.
bounds <- data_log %>%
  group_by(developmental_stage) %>%
  summarise(
    xmin = min(SVL_cm),
    xmax = max(SVL_cm)
  )
restricted_pred_TMhd <- pred_TMhd %>%
  left_join(bounds, by = c("group" = "developmental_stage")) %>%
  filter(x >= xmin & x <= xmax)

#shape des points en fonction de l'individus
shapes <- c(0, 1, 2, 3, 4, 5, 6, 8, 15, 16, 17, 18, 7, 9, 10)

regression_TMhd<-ggplot() +
  geom_point(data = data_log,
             aes(x = SVL_cm, y = TMhd_ms,
                 color = developmental_stage,
                 shape = Biological_ID),
             alpha = 0.8, size = 2.5) +
  
  geom_line(data = restricted_pred_TMhd,
            aes(x = x, y = predicted, color = group),
            size = 1.2) +
  
  geom_ribbon(data = restricted_pred_TMhd,
              aes(x = x, ymin = conf.low, ymax = conf.high, fill = group),
              alpha = 0.2) +
  
  scale_color_manual(values = c("Larva" = "#8B3A3A",
                                "Metamorph" = "#0072B2")) +
  
  scale_fill_manual(values = c("Larva" = "#8B3A3A",
                               "Metamorph" = "#0072B2")) +
  
  scale_shape_manual(values = shapes) +
  
  
  labs(x = "SVL log10",y = "TMhd log10",title = "Time to maximum hyoid depression (TMhd) relative to size") +
  
  theme_classic()
regression_TMhd




###PCD_ms###################################################################


##fit the data to a mixed model with two random effects and taking into account the interaction
Model_PCD <- lmer(PCD_ms ~ developmental_stage*SVL_cm + (1 | Stage_ID) + (1 | Biological_ID), data = data_log, REML=FALSE)

##verification of residuals normality
ggqqplot(residuals(Model_PCD))

##summary model and effect size
summary(Model_PCD)#default is satterthwaite method for degree of freedom. Can't go kenward

sjPlot::plot_model(
  Model_PCD,
  show.values = TRUE,
  show.p = TRUE,
  p.val = "satterthwaite"
)#Formatted plot of effect sizes:

sjPlot::tab_model(
  Model_PCD,
  df.method = "satterthwaite"
)#creates nice tables of model summary outputs


##type II ANCOVA
anova(Model_PCD, type=2)
#Type II Analysis of Variance Table with Satterthwaite's method
#                             Sum Sq  Mean Sq NumDF  DenDF F value    Pr(>F)    
#developmental_stage        0.257417 0.257417     1 19.143 24.4350  8.84e-05 ***
#SVL_cm                     0.002324 0.002324     1 17.740  0.2206 0.6442788    
#developmental_stage:SVL_cm 0.228158 0.228158     1 18.400 21.6577 0.0001871 ***
#significant interaction


##Equations

#Slopes
slopes_PCD <- emtrends(Model_PCD, ~ developmental_stage, var = "SVL_cm", lmer.df = "satterthwaite")
#As the interaction term between SVL and developmental stage is significant,emtrends() permits to estimate and compare the trends which are depending on the developmental stage 
summary(slopes_PCD, infer = TRUE)
#developmental_stage SVL_cm.trend   SE   df lower.CL upper.CL t.ratio p.value
#Larva                      0.595 0.68 17.7   -0.835     2.03   0.875  0.3933 NS
#Metamorph                 -5.667 1.15 19.2   -8.079    -3.25  -4.913 <0.0001 *
#Degrees-of-freedom method: satterthwaite
#Confidence level used: 0.95 

#Intercepts
emmeans(Model_PCD,
        ~ developmental_stage,
        at = list(SVL_cm = 0), lmer.df = "satterthwaite")
#developmental_stage emmean    SE   df lower.CL upper.CL
#Larva                 1.89 0.237 17.7     1.39     2.38
#Metamorph             6.84 0.973 19.2     4.80     8.88
#Degrees-of-freedom method: satterthwaite
#Confidence level used: 0.95 

##Linear_regression of predicted slopes with raw data using ggpredict

#visualization
pred_PCD <- ggpredict(Model_PCD, terms = c("SVL_cm", "developmental_stage"))#x= SVL_cm

#to restrict the predicted linear regression to the observed range of body sizes within each developmental stage.
bounds <- data_log %>%
  group_by(developmental_stage) %>%
  summarise(
    xmin = min(SVL_cm),
    xmax = max(SVL_cm)
  )
restricted_pred_PCD <- pred_PCD %>%
  left_join(bounds, by = c("group" = "developmental_stage")) %>%
  filter(x >= xmin & x <= xmax)

#shape des points en fonction de l'individus
shapes <- c(0, 1, 2, 3, 4, 5, 6, 8, 15, 16, 17, 18, 7, 9, 10)

regression_PCD<-ggplot() +
  geom_point(data = data_log,
             aes(x = SVL_cm, y = PCD_ms,
                 color = developmental_stage,
                 shape = Biological_ID),
             alpha = 0.8, size = 2.5) +
  
  geom_line(data = restricted_pred_PCD,
            aes(x = x, y = predicted, color = group),
            size = 1.2) +
  
  geom_ribbon(data = restricted_pred_PCD,
              aes(x = x, ymin = conf.low, ymax = conf.high, fill = group),
              alpha = 0.2) +
  
  scale_color_manual(values = c("Larva" = "#8B3A3A",
                                "Metamorph" = "#0072B2")) +
  
  scale_fill_manual(values = c("Larva" = "#8B3A3A",
                               "Metamorph" = "#0072B2")) +
  
  scale_shape_manual(values = shapes) +
  
  
  labs(x = "SVL log10",y = "PCD log10",title = "Prey capture duration (PCD) relative to size") +
  
  theme_classic()
regression_PCD





###DhdE_ms###################################################################


##fit the data to a mixed model with two random effects and taking into account the interaction
Model_DhdE <- lmer(DhdE_ms ~ developmental_stage*SVL_cm + (1 | Stage_ID)+(1 | Biological_ID), data = data_log, REML=FALSE)

##verification of residuals normality
ggqqplot(residuals(Model_DhdE))

##summary model and effect size
summary(Model_DhdE)#default is satterthwaite method for degree of freedom. Can't go kenward

sjPlot::plot_model(
  Model_DhdE,
  show.values = TRUE,
  show.p = TRUE,
  p.val = "satterthwaite"
)#Formatted plot of effect sizes:

sjPlot::tab_model(
  Model_DhdE,
  df.method = "satterthwaite"
)#creates nice tables of model summary outputs


##type II ANCOVA
anova(Model_DhdE, type=2)
#Type II Analysis of Variance Table with Satterthwaite's method
#                            Sum Sq Mean Sq NumDF  DenDF F value    Pr(>F)    
#developmental_stage        1.02995 1.02995     1 19.216 26.8230 5.155e-05 ***
#SVL_cm                     0.04298 0.04298     1 17.140  1.1193  0.304752    
#developmental_stage:SVL_cm 0.91575 0.91575     1 18.376 23.8488  0.000113 ***
#significant interaction



##Equations

#Slopes
slopes_DhdE <- emtrends(Model_DhdE, ~ developmental_stage, var = "SVL_cm", lmer.df = "satterthwaite")
#As the interaction term between SVL and developmental stage is significant,emtrends() permits to estimate and compare the trends which are depending on the developmental stage 
summary(slopes_DhdE, infer = TRUE)
#developmental_stage SVL_cm.trend   SE   df lower.CL upper.CL t.ratio p.value
#Larva                      0.438 1.04 17.1    -1.75     2.63   0.421  0.6788 NS
#Metamorph                 -9.668 1.78 19.4   -13.40    -5.94  -5.417 <0.0001 *
#Degrees-of-freedom method: satterthwaite
#Confidence level used: 0.95 

#Intercepts
emmeans(Model_DhdE,
        ~ developmental_stage,
        at = list(SVL_cm = 0), lmer.df = "satterthwaite")
#developmental_stage emmean    SE   df lower.CL upper.CL
#Larva                 1.80 0.363 17.1     1.04     2.57
#Metamorph             9.83 1.510 19.4     6.68    12.98
#Degrees-of-freedom method: satterthwaite
#Confidence level used: 0.95 



##Linear_regression of predicted slopes with raw data using ggpredict

#visualization
pred_DhdE <- ggpredict(Model_DhdE, terms = c("SVL_cm", "developmental_stage"))#x= SVL_cm

#to restrict the predicted linear regression to the observed range of body sizes within each developmental stage.
bounds <- data_log %>%
  group_by(developmental_stage) %>%
  summarise(
    xmin = min(SVL_cm),
    xmax = max(SVL_cm)
  )
restricted_pred_DhdE <- pred_DhdE %>%
  left_join(bounds, by = c("group" = "developmental_stage")) %>%
  filter(x >= xmin & x <= xmax)

#shape des points en fonction de l'individus
shapes <- c(0, 1, 2, 3, 4, 5, 6, 8, 15, 16, 17, 18, 7, 9, 10)

regression_DhdE<-ggplot() +
  geom_point(data = data_log,
             aes(x = SVL_cm, y = DhdE_ms,
                 color = developmental_stage,
                 shape = Biological_ID),
             alpha = 0.8, size = 2.5) +
  
  geom_line(data = restricted_pred_DhdE,
            aes(x = x, y = predicted, color = group),
            size = 1.2) +
  
  geom_ribbon(data = restricted_pred_DhdE,
              aes(x = x, ymin = conf.low, ymax = conf.high, fill = group),
              alpha = 0.2) +
  
  scale_color_manual(values = c("Larva" = "#8B3A3A",
                                "Metamorph" = "#0072B2")) +
  
  scale_fill_manual(values = c("Larva" = "#8B3A3A",
                               "Metamorph" = "#0072B2")) +
  
  scale_shape_manual(values = shapes) +
  
  
  labs(x = "SVL log10",y = "DhdE log10",title = "Duration of hyoid elevation (DhdE) relative to size") +
  
  theme_classic()
regression_DhdE




###DG_ms###################################################################


##fit the data to a mixed model with two random effects and taking into account the interaction
Model_DG <- lmer(DG_ms ~ developmental_stage*SVL_cm + (1 | Stage_ID)+(1 | Biological_ID), data = data_log, REML=FALSE)

##verification of residuals normality
ggqqplot(residuals(Model_DG))

##summary model and effect size
summary(Model_DG)#default is satterthwaite method for degree of freedom. Can't go kenward

sjPlot::plot_model(
  Model_DG,
  show.values = TRUE,
  show.p = TRUE,
  p.val = "satterthwaite"
)#Formatted plot of effect sizes:

sjPlot::tab_model(
  Model_DG,
  df.method = "satterthwaite"
)#creates nice tables of model summary outputs


##type II ANCOVA
anova(Model_DG, type=2)
#Type II Analysis of Variance Table with Satterthwaite's method
#                            Sum Sq Mean Sq NumDF  DenDF F value    Pr(>F)    
#developmental_stage        0.40226 0.40226     1 25.318 36.3347 2.554e-06 ***
#SVL_cm                     0.04376 0.04376     1 16.289  3.9522   0.06388 .  
#developmental_stage:SVL_cm 0.41763 0.41763     1 23.013 37.7228 2.884e-06 ***
#significant interaction



##Equations

#slopes
slopes_DG <- emtrends(Model_DG, ~ developmental_stage, var = "SVL_cm", lmer.df = "satterthwaite")
#As the interaction term between SVL and developmental stage is significant,emtrends() permits to estimate and compare the trends which are depending on the developmental stage 
summary(slopes_DG, infer = TRUE)
#developmental_stage SVL_cm.trend    SE   df lower.CL upper.CL t.ratio p.value
#Larva                       0.88 0.241 15.6    0.368     1.39   3.653  0.0022 *
#Metamorph                  -2.32 0.461 25.9   -3.263    -1.37  -5.021 <0.0001 *
#Degrees-of-freedom method: satterthwaite
#Confidence level used: 0.95 

#intercepts
emmeans(Model_DG,
        ~ developmental_stage,
        at = list(SVL_cm = 0), lmer.df = "satterthwaite")
#developmental_stage emmean     SE   df lower.CL upper.CL
#Larva                  1.4 0.0843 15.9     1.22     1.58
#Metamorph              3.8 0.3890 25.9     3.00     4.60

#Degrees-of-freedom method: satterthwaite
#Confidence level used: 0.95 



##Linear_regression of predicted slopes with raw data using ggpredict

#visualization
pred_DG <- ggpredict(Model_DG, terms = c("SVL_cm", "developmental_stage"))#x= SVL_cm

#to restrict the predicted linear regression to the observed range of body sizes within each developmental stage.
bounds <- data_log %>%
  group_by(developmental_stage) %>%
  summarise(
    xmin = min(SVL_cm),
    xmax = max(SVL_cm)
  )
restricted_pred_DG <- pred_DG %>%
  left_join(bounds, by = c("group" = "developmental_stage")) %>%
  filter(x >= xmin & x <= xmax)

#shape for each individual
shapes <- c(0, 1, 2, 3, 4, 5, 6, 8, 15, 16, 17, 18, 7, 9, 10)

regression_DG<-ggplot() +
  geom_point(data = data_log,
             aes(x = SVL_cm, y = DG_ms,
                 color = developmental_stage,
                 shape = Biological_ID),
             alpha = 0.8, size = 2.5) +
  
  geom_line(data = restricted_pred_DG,
            aes(x = x, y = predicted, color = group),
            size = 1.2) +
  
  geom_ribbon(data = restricted_pred_DG,
              aes(x = x, ymin = conf.low, ymax = conf.high, fill = group),
              alpha = 0.2) +
  
  scale_color_manual(values = c("Larva" = "#8B3A3A",
                                "Metamorph" = "#0072B2")) +
  
  scale_fill_manual(values = c("Larva" = "#8B3A3A",
                               "Metamorph" = "#0072B2")) +
  
  scale_shape_manual(values = shapes) +
  
  
  labs(x = "SVL log10",y = "DG log10",title = "Duration of the gape (DG) relative to size") +
  
  theme_classic()
regression_DG



####FIGURES


###Figure S1

qq_small <- function(res) ggqqplot(res, size = 0.5, shape=1)
theme <- theme(
  plot.title = element_text(size = 9),
  axis.title.x = element_text(size = 8),
  axis.title.y = element_text(size = 8),
  axis.text.x  = element_text(size = 8),
  axis.text.y  = element_text(size = 8)
)

p1  <- qq_small(residuals(Model_MGA))  + ggtitle("MGA residuals  - full model") + theme
p2  <- qq_small(residuals(Model_TMG))  + ggtitle("TMG residuals - full model") + theme
p3  <- qq_small(residuals(Model_MG))  + ggtitle("MG residuals - full model") + theme
p4  <- qq_small(residuals(Model2_MG))  + ggtitle("MG residuals - reduced model") + theme
p5  <- qq_small(residuals(Model_JCD))  + ggtitle("JCD residuals - full model") + theme
p6  <- qq_small(residuals(Model_DG))   + ggtitle("DG residuals - full model") + theme
p7  <- qq_small(residuals(Model_MHA))  + ggtitle("MHA residuals - full model") + theme
p8  <- qq_small(residuals(Model_Mhd)) + ggtitle("Mhd residuals - full model") + theme
p9  <- qq_small(residuals(Model2_Mhd)) + ggtitle("Mhd residuals - reduced model") + theme
p10  <- qq_small(residuals(Model_TMhd)) + ggtitle("TMhd residuals - full model") + theme
p11  <- qq_small(residuals(Model_DhdE)) + ggtitle("DhdE residuals - full model") + theme
p12 <- qq_small(residuals(Model_PCD))  + ggtitle("PCD residuals - full model") + theme

# Display in two columns and four rows
ggarrange(
  p3, p4, p1,
  p8, p9, p7,
  p2, p5, p6,
  p10, p11,p12,
  ncol = 3, nrow = 4
)



###Figure 2: Buccal expansion metrics and angle.

#sur 2 lignes
p1 <- regression2_MG + theme(legend.position = "none")
p2 <- regression_MGA + theme(legend.position = "none")
p3 <- regression2_Mhd + theme(legend.position = "none")

layout <- "
AB
CL
"

figure2 <- p1 + p2 + p3 + guide_area() +
  plot_layout(design = layout, guides = "collect")
figure2





###Figure 3: mouth movement duration 

p1 <- regression_TMG + theme(legend.position = "none")
p2 <- regression_JCD + theme(legend.position = "none")
p3 <- regression_DG + theme(legend.position = "none")

layout <- "
AB
CL
"

figure3 <- p1 + p2 + p3 + guide_area() +
  plot_layout(design = layout, guides = "collect")
figure3



###Figure 4: Hyoid movement duration and total prey capture duration

p1 <- regression_TMhd + theme(legend.position = "none")
p2 <- regression_DhdE + theme(legend.position = "none")
p3 <- regression_PCD + theme(legend.position = "none")

layout <- "
AB
CL
"

figure4 <- p1 + p2 + p3 + guide_area() +
  plot_layout(design = layout, guides = "collect")
figure4


###Figure 5: head angle
regression_MHA+ theme(legend.position = "none")



###Figures' legends
legend <- get_legend(regression_MGA)
legend_figure2<-plot_grid(legend)
legend_figure2


library(cowplot)

regression_MGA_legend <- regression_MGA +
  guides(
    shape=guide_legend(ncol = 3),
    fill = guide_legend(ncol = 3),
    color = guide_legend(ncol = 3)
  )



