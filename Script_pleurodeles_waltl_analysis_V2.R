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


##verification of residuals normality
ggqqplot(residuals(Model_MGA))


##summary model and effect size
summary(Model_MGA)#default is satterthwaite method for degree of fredom. Can't go kenward

estimate_MGA<-sjPlot::plot_model(Model_MGA, 
                   show.values=TRUE, show.p=TRUE)#Formatted plot of effect sizes:
estimate_MGA
model_summary_MGA<-sjPlot:: tab_model(Model_MGA)#creates nice tables of model summary outputs


##type II ANCOVA
anova(Model_MGA, type=2)
#Type II Analysis of Variance Table with Satterthwaite's method
#                            Sum Sq Mean Sq NumDF  DenDF F value  Pr(>F) 
#developmental_stage        0.28884 0.28884     1 18.499  6.1212 0.02324 *
#SVL_cm                     0.12880 0.12880     1 15.772  2.7295 0.11827
#developmental_stage:SVL_cm 0.25460 0.25460     1 17.741  5.3956 0.03229 *
#l'interaction est significative 


##Linear_regression of predicted slopes with raw data using ggpredict

#visualization
pred_MGA <- ggpredict(Model_MGA, terms = c("SVL_cm", "developmental_stage"))#x= SVL_cm

#to restrict the predicted linear regression to the observed range of body sizes within each developmental stage.
bounds <- data_log %>%
  group_by(developmental_stage) %>%
  summarise(
    xmin = min(SVL_cm),
    xmax = max(SVL_cm)
  )
pred2_MGA <- pred_MGA %>%
  left_join(bounds, by = c("group" = "developmental_stage")) %>%
  filter(x >= xmin & x <= xmax)

#shape for each individual
shapes <- c(0, 1, 2, 3, 4, 5, 6, 8, 15, 16, 17, 18, 7, 9, 10, 11, 12, 13, 14)

regression_MGA<-ggplot() +
  geom_point(data = data_log,
             aes(x = SVL_cm, y = MGA_degree,
                 color = developmental_stage,
                 shape = ind),
             alpha = 0.8, size = 2.5) +
  
  geom_line(data = pred2_MGA,
            aes(x = x, y = predicted, color = group),
            size = 1.2) +
  
  geom_ribbon(data = pred2_MGA,
              aes(x = x, ymin = conf.low, ymax = conf.high, fill = group),
              alpha = 0.2) +
  
  scale_color_manual(values = c("Larva" = "#8B3A3A",
                                "Metamorph" = "#0072B2")) +
  
  scale_fill_manual(values = c("Larva" = "#8B3A3A",
                               "Metamorph" = "#0072B2")) +
  
  scale_shape_manual(values = shapes) +
  
  labs(x = "SVL log1p",y = "MGA log1p",title = "Maximum gape angle (MGA) relative to size") +
  
  theme_classic()
regression_MGA


##Equations

#slope
slopes_MGA <- emtrends(Model_MGA, ~ developmental_stage, var = "SVL_cm", lmer.df = "satterthwaite")
summary(slopes_MGA, infer = TRUE)
#developmental_stage SVL_cm.trend    SE   df lower.CL upper.CL t.ratio p.value
#Larva                      0.278 0.494 15.4   -0.772     1.33   0.563  0.5815
#Metamorph                  2.278 0.705 19.1    0.803     3.75   3.231  0.0044
#Degrees-of-freedom method: satterthwaite
#Confidence level used: 0.95 

#intercept
emmeans(Model_MGA,
        ~ developmental_stage,
        at = list(SVL_cm = 0), lmer.df = "satterthwaite")
#developmental_stage emmean    SE   df lower.CL upper.CL
#Larva                3.024 0.577 15.4     1.80     4.25
#Metamorph           -0.869 1.460 19.1    -3.93     2.19
#Degrees-of-freedom method: satterthwaite
#Confidence level used: 0.95 



###TMG_ms###################################################################


##fit the data to a mixed model with random effects for ind and taking into account the interaction
Model_TMG <- lmer(TMG_ms ~ developmental_stage*SVL_cm + (1 | ind), data = data_log, REML=FALSE)


##verification of residuals normality
ggqqplot(residuals(Model_TMG))


##summary model and effect size
summary(Model_TMG)#default is satterthwaite method for degree of fredom. Can't go kenward

sjPlot::plot_model(Model_TMG, 
                   show.values=TRUE, show.p=TRUE)#Formatted plot of effect sizes:

model_summary_TMG<-sjPlot:: tab_model(Model_TMG)#creates nice tables of model summary outputs
model_summary_TMG


##type II ANCOVA
anova(Model_TMG, type=2)
#Type II Analysis of Variance Table with Satterthwaite's method
#                            Sum Sq Mean Sq NumDF  DenDF F value    Pr(>F)
#developmental_stage        1.64577 1.64577     1 20.660 36.5290 5.733e-06 ***
#SVL_cm                     0.39744 0.39744     1 13.888  8.8214   0.01021 *
#developmental_stage:SVL_cm 1.64207 1.64207     1 18.672 36.4469 8.937e-06 ***
#l'interaction est significative 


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
pred2_TMG <- pred_TMG %>%
  left_join(bounds, by = c("group" = "developmental_stage")) %>%
  filter(x >= xmin & x <= xmax)

#shape for each individual
shapes <- c(0, 1, 2, 3, 4, 5, 6, 8, 15, 16, 17, 18, 7, 9, 10, 11, 12, 13, 14)

regression_TMG<-ggplot() +
  geom_point(data = data_log,
             aes(x = SVL_cm, y = TMG_ms,
                 color = developmental_stage,
                 shape = ind),
             alpha = 0.8, size = 2.5) +
  
  geom_line(data = pred2_TMG,
            aes(x = x, y = predicted, color = group),
            size = 1.2) +
  
  geom_ribbon(data = pred2_TMG,
              aes(x = x, ymin = conf.low, ymax = conf.high, fill = group),
              alpha = 0.2) +
  
  scale_color_manual(values = c("Larva" = "#8B3A3A",
                                "Metamorph" = "#0072B2")) +
  
  scale_fill_manual(values = c("Larva" = "#8B3A3A",
                               "Metamorph" = "#0072B2")) +
  
  scale_shape_manual(values = shapes) +
  
  labs(x = "SVL log1p",y = "TMG log1p",title = "Time to maximum gape angle (TMG) relative to size") +
  
  theme_classic()

regression_TMG


##Equations

#slopes
slopes_TMG <- emtrends(Model_TMG, ~ developmental_stage, var = "SVL_cm", lmer.df = "satterthwaite")
#As the interaction term between SVL and developmental stage is significant,emtrends() permits to estimate and compare the trends which are depending on the developmental stage 
summary(slopes_TMG, infer = TRUE)
#developmental_stage SVL_cm.trend    SE   df lower.CL upper.CL t.ratio p.value
#Larva                       1.34 0.276 13.0    0.744    1.937   4.853  0.0003
#Metamorph                  -1.75 0.431 22.1   -2.644   -0.856  -4.060  0.0005
#Degrees-of-freedom method: satterthwaite
#Confidence level used: 0.95 

#intercepts
emmeans(Model_TMG,
        ~ developmental_stage,
        at = list(SVL_cm = 0), lmer.df = "satterthwaite")
#developmental_stage emmean    SE   df lower.CL upper.CL
#Larva                 1.31 0.323 13.1    0.613     2.01
#Metamorph             7.06 0.894 22.1    5.205     8.91
#Degrees-of-freedom method: satterthwaite
#Confidence level used: 0.95 



###MG_cm###################################################################


##fit the data to a mixed model with random effects for ind and taking into account the interaction
Model_MG <- lmer(MG_cm ~ developmental_stage*SVL_cm + (1 | ind), data = data_log, REML=FALSE)


##verification of residuals normality
ggqqplot(residuals(Model_MG))


##summary model and effect size
summary(Model_MG)#default is satterthwaite method for degree of fredom. Can't go kenward

sjPlot::plot_model(Model_MG, 
                   show.values=TRUE, show.p=TRUE)#Formatted plot of effect sizes:

sjPlot:: tab_model(Model_MG)#creates nice tables of model summary outputs


##type II ANCOVA
anova(Model_MG, type=2)
#Type II Analysis of Variance Table with Satterthwaite's method
#                              Sum Sq   Mean Sq NumDF  DenDF F value  Pr(>F) 
#developmental_stage        0.0000917 0.0000917     1 18.588  0.0337 0.85642 
#SVL_cm                     0.0167863 0.0167863     1 15.923  6.1625 0.02459 *
#developmental_stage:SVL_cm 0.0000002 0.0000002     1 17.849  0.0001 0.99412 
#l'interaction est significative 


##mixed model without interaction to increase statistical power
Model2_MG <- lmer(MG_cm ~ developmental_stage + SVL_cm + (1 | ind), data = data_log, REML=FALSE)
summary(Model2_MG)
sjPlot::plot_model(Model2_MG, 
                   show.values=TRUE, show.p=TRUE)#Formatted plot of effect sizes:
model_summary_MG<-sjPlot:: tab_model(Model2_MG)#
model_summary_MG


##verification of residuals normality
ggqqplot(residuals(Model2_MG))


##Type II ANCOVA
anova(Model2_MG, type=2)
#Type II Analysis of Variance Table with Satterthwaite's method
#                       Sum Sq   Mean Sq NumDF  DenDF F value  Pr(>F) 
#developmental_stage 0.0016652 0.0016652     1 16.571  0.6113 0.44533
#SVL_cm              0.0179743 0.0179743     1 16.625  6.5986 0.02017 *
#MG is impacted by size alone


##Linear_regression of predicted slopes with raw data using ggpredict

#visualization
pred_MG <- ggpredict(Model2_MG, terms = "SVL_cm")
pred_MG <- pred_MG[order(pred_MG$x), ]

#shape for each individual
shapes <- c(0, 1, 2, 3, 4, 5, 6, 8, 15, 16, 17, 18, 7, 9, 10, 11, 12, 13, 14)

regression_MG<-ggplot() +
  geom_point(data = data_log,
             aes(x = SVL_cm, y = MG_cm,
                 color = developmental_stage,
                 shape = ind),
             alpha = 0.8, size = 2.5) +
  
  geom_line(data = pred_MG,
            aes(x = x, y = predicted),
            color = "black",
            size = 1.2) +
  
  geom_ribbon(data = pred_MG,
              aes(x = x, ymin = conf.low, ymax = conf.high),
              fill = "grey80",
              alpha = 0.5) +
  
  scale_color_manual(values = c("Larva" = "#8B3A3A",
                                "Metamorph" = "#0072B2")) +
  
  scale_shape_manual(values = shapes) +
  
  labs(x = "SVL log1p",y = "MG log1p",title = "Maximum gape distance (MG)relative to size") +
  
  theme_classic()

regression_MG

##Equation

#slope
slopes_MG <- emtrends(Model2_MG, ~ 1, var = "SVL_cm", lmer.df = "satterthwaite")
summary(slopes_MG, infer = TRUE)
#1       SVL_cm.trend     SE   df lower.CL upper.CL t.ratio p.value
#overall        0.254 0.0988 16.6    0.045    0.463   2.569  0.0202
#Results are averaged over the levels of: developmental_stage
#Degrees-of-freedom method: satterthwaite
#Confidence level used: 0.95 

#intercept
emmeans(Model2_MG,
        ~ 1,
        at = list(SVL_cm = 0), lmer.df = "satterthwaite")
#1       emmean   SE   df lower.CL upper.CL
#overall -0.106 0.16 16.6   -0.445    0.232
#Results are averaged over the levels of: developmental_stage 
#Degrees-of-freedom method: satterthwaite
#Confidence level used: 0.95



###JCD_ms###################################################################


##fit the data to a mixed model with random effects for ind and taking into account the interaction
Model_JCD <- lmer(JCD_ms ~ developmental_stage*SVL_cm + (1 | ind), data = data_log, REML=FALSE)


##verification of residuals normality
ggqqplot(residuals(Model_JCD))


##summary model and effect size
summary(Model_JCD)#default is satterthwaite method for degree of fredom. Can't go kenward

sjPlot::plot_model(Model_JCD, 
                   show.values=TRUE, show.p=TRUE)#Formatted plot of effect sizes:

model_summary_JCD<-sjPlot:: tab_model(Model_JCD)#creates nice tables of model summary outputs
model_summary_JCD


##type II ANCOVA
anova(Model_JCD, type=2)
#Type II Analysis of Variance Table with Satterthwaite's method
#                           Sum Sq Mean Sq NumDF  DenDF F value    Pr(>F) 
#developmental_stage        3.4567  3.4567     1 23.420 36.5063 3.402e-06 ***
#SVL_cm                     0.0394  0.0394     1 15.954  0.4166    0.5278
#developmental_stage:SVL_cm 3.3632  3.3632     1 21.242 35.5190 6.178e-06 *** 
#significant interaction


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
pred2_JCD <- pred_JCD %>%
  left_join(bounds, by = c("group" = "developmental_stage")) %>%
  filter(x >= xmin & x <= xmax)

#shape for each individual
shapes <- c(0, 1, 2, 3, 4, 5, 6, 8, 15, 16, 17, 18, 7, 9, 10, 11, 12, 13, 14)

regression_JCD<-ggplot() +
  geom_point(data = data_log,
             aes(x = SVL_cm, y = JCD_ms,
                 color = developmental_stage,
                 shape = ind),
             alpha = 0.8, size = 2.5) +
  
  geom_line(data = pred2_JCD,
            aes(x = x, y = predicted, color = group),
            size = 1.2) +
  
  geom_ribbon(data = pred2_JCD,
              aes(x = x, ymin = conf.low, ymax = conf.high, fill = group),
              alpha = 0.2) +
  
  scale_color_manual(values = c("Larva" = "#8B3A3A",
                                "Metamorph" = "#0072B2")) +
  
  scale_fill_manual(values = c("Larva" = "#8B3A3A",
                               "Metamorph" = "#0072B2")) +
  
  scale_shape_manual(values = shapes) +
  
  labs(x = "SVL log1p",y = "JCD log1p",title = "Jaw closing duration (JCD) relative to size") +
  
  theme_classic()
regression_JCD

##Equations

#slopes
slopes_JCD <- emtrends(Model_JCD, ~ developmental_stage, var = "SVL_cm", lmer.df = "satterthwaite")
#As the interaction term between SVL and developmental stage is significant,emtrends() permits to estimate and compare the trends which are depending on the developmental stage 
summary(slopes_JCD, infer = TRUE)
#developmental_stage SVL_cm.trend    SE   df lower.CL upper.CL t.ratio p.value
#Larva                       1.14 0.404 14.9    0.282     2.01   2.829  0.0127
#Metamorph                  -3.32 0.630 25.0   -4.612    -2.02  -5.266 <0.0001
#Degrees-of-freedom method: satterthwaite
#Confidence level used: 0.95 

#intercepts
emmeans(Model_JCD,
        ~ developmental_stage,
        at = list(SVL_cm = 0), lmer.df = "satterthwaite")
#developmental_stage emmean    SE   df lower.CL upper.CL
#Larva                  2.2 0.473 15.1     1.19      3.2
#Metamorph             10.6 1.310 25.0     7.90     13.3
#Degrees-of-freedom method: satterthwaite
#Confidence level used: 0.95



###MHA_degree###################################################################


##fit a mixed model to the data with random effects for ind and taking into account the interaction
Model_MHA <- lmer(MHA_degree ~ developmental_stage*SVL_cm + (1 | ind), data = data_log, REML=FALSE)


##verification of residuals normality
ggqqplot(residuals(Model_MHA))


##summary model and effect size
summary(Model_MHA)#default is satterthwaite method for degree of fredom. Can't go kenward

sjPlot::plot_model(Model_MHA, 
                   show.values=TRUE, show.p=TRUE)#Formatted plot of effect sizes:

sjPlot:: tab_model(Model_MHA)#creates nice tables of model summary outputs


##type II ANCOVA
anova(Model_MHA, type=2)
#Type II Analysis of Variance Table with Satterthwaite's method
#                           Sum Sq Mean Sq NumDF  DenDF F value   Pr(>F)
#developmental_stage        3.7204  3.7204     1 25.473  8.1276 0.008523 **
#SVL_cm                     0.1222  0.1222     1 10.146  0.2670 0.616448 
#developmental_stage:SVL_cm 3.9685  3.9685     1 20.602  8.6695 0.007849 **
#significant interaction


##Linear_regression of predicted slopes with raw data using ggpredict

#visualization
pred_MHA <- ggpredict(Model_MHA, terms = c("SVL_cm", "developmental_stage"))#x= SVL_cm

#to restrict the predicted linear regression to the observed range of body sizes within each developmental stage.
bounds <- data_log %>%
  group_by(developmental_stage) %>%
  summarise(
    xmin = min(SVL_cm),
    xmax = max(SVL_cm)
  )
pred2_MHA <- pred_MHA %>%
  left_join(bounds, by = c("group" = "developmental_stage")) %>%
  filter(x >= xmin & x <= xmax)

#shape des points en fonction de l'individus
shapes <- c(0, 1, 2, 3, 4, 5, 6, 8, 15, 16, 17, 18, 7, 9, 10, 11, 12, 13, 14)

regression_MHA<-ggplot() +
  geom_point(data = data_log,
             aes(x = SVL_cm, y = MHA_degree,
                 color = developmental_stage,
                 shape = ind),
             alpha = 0.8, size = 2.5) +
  
  geom_line(data = pred2_MHA,
            aes(x = x, y = predicted, color = group),
            size = 1.2) +
  
  geom_ribbon(data = pred2_MHA,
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


##Equations

#slopes
slopes_MHA <- emtrends(Model_MHA, ~ developmental_stage, var = "SVL_cm", lmer.df = "satterthwaite")
#As the interaction term between SVL and developmental stage is significant,emtrends() permits to estimate and compare the trends which are depending on the developmental stage 
summary(slopes_MHA, infer = TRUE)
#developmental_stage SVL_cm.trend    SE    df lower.CL upper.CL t.ratio p.value
#Larva                       0.87 0.494  8.36   -0.262    2.002   1.759  0.1149
#Metamorph                  -2.25 0.937 28.62   -4.168   -0.332  -2.401  0.0231
#Degrees-of-freedom method: satterthwaite
#Confidence level used: 0.95 

#intercepts
emmeans(Model_MHA,
        ~ developmental_stage,
        at = list(SVL_cm = 0), lmer.df = "satterthwaite")
#developmental_stage emmean    SE    df lower.CL upper.CL
#Larva                 1.08 0.582  8.61    -0.25      2.4
#Metamorph             6.87 1.950 28.90     2.89     10.8
#Degrees-of-freedom method: satterthwaite
#Confidence level used: 0.95 



###Mhd_cm###################################################################


##fit the data to a mixed model with random effects for ind and taking into account the interaction
Model_Mhd <- lmer(Mhd_cm ~ developmental_stage*SVL_cm + (1 | ind), data = data_log, REML=FALSE)


##verification of residuals normality
ggqqplot(residuals(Model_Mhd))


##summary model and effect size
summary(Model_Mhd)#default is satterthwaite method for degree of fredom. Can't go kenward

sjPlot::plot_model(Model_Mhd, 
                   show.values=TRUE, show.p=TRUE)#Formatted plot of effect sizes:

sjPlot:: tab_model(Model_Mhd)#creates nice tables of model summary outputs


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
sjPlot::plot_model(Model2_Mhd, 
                   show.values=TRUE, show.p=TRUE)#Formatted plot of effect sizes:
model_summary_Mhd<-sjPlot:: tab_model(Model2_Mhd)#


##verification of residuals normality
ggqqplot(residuals(Model2_Mhd))


##Type II ANCOVA
anova(Model2_Mhd, type=2)
#Type II Analysis of Variance Table with Satterthwaite's method
#                       Sum Sq   Mean Sq NumDF  DenDF F value  Pr(>F) 
#developmental_stage 0.0000002 0.0000002     1 15.058  0.0000 0.99500
#SVL_cm              0.0191058 0.0191058     1 15.106  3.9201 0.06623 .
#results are not significant anymore for SVL


##Linear_regression of predicted slopes with raw data using ggpredict

#visualization
pred_Mhd <- ggpredict(Model2_Mhd, terms = "SVL_cm")
pred_Mhd <- pred_Mhd[order(pred_Mhd$x), ]

#shape des points en fonction de l'individus
shapes <- c(0, 1, 2, 3, 4, 5, 6, 8, 15, 16, 17, 18, 7, 9, 10, 11, 12, 13, 14)

regression_Mhd<-ggplot() +
  geom_point(data = data_log,
             aes(x = SVL_cm, y = Mhd_cm,
                 color = developmental_stage,
                 shape = ind),
             alpha = 0.8, size = 2.5) +
  
  geom_line(data = pred_Mhd,
            aes(x = x, y = predicted),
            color = "black",
            size = 1.2) +
  
  geom_ribbon(data = pred_Mhd,
              aes(x = x, ymin = conf.low, ymax = conf.high),
              fill = "grey80",
              alpha = 0.5) +
  
  scale_color_manual(values = c("Larva" = "#8B3A3A",
                                "Metamorph" = "#0072B2")) +
  
  scale_shape_manual(values = shapes) +
  
  labs(x = "SVL log1p",y = "Mhd log1p",title = "Maximum hyoid depression (Mhd) relative to size") +
  
  theme_classic()

regression_Mhd


##Equation

#slope
slopes_Mhd <- emtrends(Model2_Mhd, ~ 1, var = "SVL_cm", lmer.df = "satterthwaite")
#As the interaction term between SVL and developmental stage is significant,emtrends() permits to estimate and compare the trends which are depending on the developmental stage 
summary(slopes_Mhd, infer = TRUE)
#1       SVL_cm.trend    SE   df lower.CL upper.CL t.ratio p.value
#overall        0.246 0.124 15.1  -0.0187    0.511   1.980  0.0662
#Results are averaged over the levels of: developmental_stage 
#Degrees-of-freedom method: satterthwaite
#Confidence level used: 0.95 

#intercept
emmeans(Model2_Mhd,
        ~ 1,
        at = list(SVL_cm = 0), lmer.df = "satterthwaite")
#1       emmean    SE   df lower.CL upper.CL
#overall 0.0156 0.202 15.1   -0.414    0.445
#Results are averaged over the levels of: developmental_stage 
#Degrees-of-freedom method: satterthwaite
#Confidence level used: 0.95



###TMhd_ms###################################################################


##fit the data to a mixed model with random effects for ind and taking into account the interaction
Model_TMhd <- lmer(TMhd_ms ~ developmental_stage*SVL_cm + (1 | ind), data = data_log, REML=FALSE)


##verification of residuals normality
ggqqplot(residuals(Model_TMhd))


##summary model and effect size
summary(Model_TMhd)#default is satterthwaite method for degree of fredom. Can't go kenward

sjPlot::plot_model(Model_TMhd, 
                   show.values=TRUE, show.p=TRUE)#Formatted plot of effect sizes:

sjPlot:: tab_model(Model_TMhd)#creates nice tables of model summary outputs


##type II ANCOVA
anova(Model_TMhd, type=2)
#Type II Analysis of Variance Table with Satterthwaite's method
#                           Sum Sq Mean Sq NumDF  DenDF F value   Pr(>F)
#developmental_stage        1.1728  1.1728     1 33.431  6.5224 0.015389 * 
#SVL_cm                     2.0255  2.0255     1 13.920 11.2644 0.004738 **
#developmental_stage:SVL_cm 1.6909  1.6909     1 27.406  9.4038 0.004829 **
#interaction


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
pred2_TMhd <- pred_TMhd %>%
  left_join(bounds, by = c("group" = "developmental_stage")) %>%
  filter(x >= xmin & x <= xmax)

#shape des points en fonction de l'individus
shapes <- c(0, 1, 2, 3, 4, 5, 6, 8, 15, 16, 17, 18, 7, 9, 10, 11, 12, 13, 14)

regression_TMhd<-ggplot() +
  geom_point(data = data_log,
             aes(x = SVL_cm, y = TMhd_ms,
                 color = developmental_stage,
                 shape = ind),
             alpha = 0.8, size = 2.5) +
  
  geom_line(data = pred2_TMhd,
            aes(x = x, y = predicted, color = group),
            size = 1.2) +
  
  geom_ribbon(data = pred2_TMhd,
              aes(x = x, ymin = conf.low, ymax = conf.high, fill = group),
              alpha = 0.2) +
  
  scale_color_manual(values = c("Larva" = "#8B3A3A",
                                "Metamorph" = "#0072B2")) +
  
  scale_fill_manual(values = c("Larva" = "#8B3A3A",
                               "Metamorph" = "#0072B2")) +
  
  scale_shape_manual(values = shapes) +
  
  
  labs(x = "SVL log1p",y = "TMhd log1p",title = "Time to maximum hyoid depression (TMhd) relative to size") +
  
  theme_classic()
regression_TMhd


##Equations

#Slopes
slopes_TMhd <- emtrends(Model_TMhd, ~ developmental_stage, var = "SVL_cm", lmer.df = "satterthwaite")
#As the interaction term between SVL and developmental stage is significant,emtrends() permits to estimate and compare the trends which are depending on the developmental stage 
summary(slopes_TMhd, infer = TRUE)
#developmental_stage SVL_cm.trend    SE   df lower.CL upper.CL t.ratio p.value
#Larva                      1.343 0.311 11.5    0.663    2.023   4.324  0.0011
#MMetamorph                 -0.697 0.588 37.2   -1.888    0.495  -1.184  0.2438
#Degrees-of-freedom method: satterthwaite
#Confidence level used: 0.95 

#Intercepts
emmeans(Model_TMhd,
        ~ developmental_stage,
        at = list(SVL_cm = 0), lmer.df = "satterthwaite")
#developmental_stage emmean    SE   df lower.CL upper.CL
#Larva                 1.91 0.365 11.9     1.12     2.71
#Metamorph             5.17 1.220 37.6     2.70     7.65
#Degrees-of-freedom method: satterthwaite
#Confidence level used: 0.95 



###PCD_ms###################################################################


##fit the data to a mixed model with random effects for ind and taking into account the interaction
Model_PCD <- lmer(PCD_ms ~ developmental_stage*SVL_cm + (1 | ind), data = data_log, REML=FALSE)


##verification of residuals normality
ggqqplot(residuals(Model_PCD))


##summary model and effect size
summary(Model_PCD)#default is satterthwaite method for degree of fredom. Can't go kenward

sjPlot::plot_model(Model_PCD, 
                   show.values=TRUE, show.p=TRUE)#Formatted plot of effect sizes:

model_summary_PCD<-sjPlot:: tab_model(Model_PCD)#creates nice tables of model summary outputs
model_summary_PCD


##type II ANCOVA
anova(Model_PCD, type=2)
#Type II Analysis of Variance Table with Satterthwaite's method
#                            Sum Sq Mean Sq NumDF  DenDF F value    Pr(>F)
#developmental_stage        1.26451 1.26451     1 18.880 22.1750 0.0001552 ***
#SVL_cm                     0.03699 0.03699     1 17.824  0.6487 0.4311876
#developmental_stage:SVL_cm 1.08495 1.08495     1 18.595 19.0262 0.0003510 ***
#interaction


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
pred2_PCD <- pred_PCD %>%
  left_join(bounds, by = c("group" = "developmental_stage")) %>%
  filter(x >= xmin & x <= xmax)

#shape des points en fonction de l'individus
shapes <- c(0, 1, 2, 3, 4, 5, 6, 8, 15, 16, 17, 18, 7, 9, 10, 11, 12, 13, 14)

regression_PCD<-ggplot() +
  geom_point(data = data_log,
             aes(x = SVL_cm, y = PCD_ms,
                 color = developmental_stage,
                 shape = ind),
             alpha = 0.8, size = 2.5) +
  
  geom_line(data = pred2_PCD,
            aes(x = x, y = predicted, color = group),
            size = 1.2) +
  
  geom_ribbon(data = pred2_PCD,
              aes(x = x, ymin = conf.low, ymax = conf.high, fill = group),
              alpha = 0.2) +
  
  scale_color_manual(values = c("Larva" = "#8B3A3A",
                                "Metamorph" = "#0072B2")) +
  
  scale_fill_manual(values = c("Larva" = "#8B3A3A",
                               "Metamorph" = "#0072B2")) +
  
  scale_shape_manual(values = shapes) +
  
  labs(x = "SVL log1p",y = "PCD log1p",title = "Prey capture duration (PCD) relative to size") +
  
  theme_classic()
regression_PCD


##Equations

#slopes
slopes_PCD <- emtrends(Model_PCD, ~ developmental_stage, var = "SVL_cm", lmer.df = "satterthwaite")
#As the interaction term between SVL and developmental stage is significant,emtrends() permits to estimate and compare the trends which are depending on the developmental stage 
summary(slopes_PCD, infer = TRUE)
#developmental_stage SVL_cm.trend   SE   df lower.CL upper.CL t.ratio p.value
#Larva                       0.81 0.95 17.7    -1.19     2.81   0.852  0.4054
#Metamorph                  -6.24 1.31 19.1    -8.97    -3.50  -4.773  0.0001
#Degrees-of-freedom method: satterthwaite
#Confidence level used: 0.95 

#Intercepts
emmeans(Model_PCD,
        ~ developmental_stage,
        at = list(SVL_cm = 0), lmer.df = "satterthwaite")
#developmental_stage emmean   SE   df lower.CL upper.CL
#Larva                 3.89 1.11 17.7     1.56     6.23
#Metamorph            17.70 2.71 19.1    12.02    23.38
#Degrees-of-freedom method: satterthwaite
#Confidence level used: 0.95 



###DhdE_ms###################################################################


##fit the data to a mixed model with random effects for ind and taking into account the interaction
Model_DhdE <- lmer(DhdE_ms ~ developmental_stage*SVL_cm + (1 | ind), data = data_log, REML=FALSE)


##verification of residuals normality
ggqqplot(residuals(Model_DhdE))


##summary model and effect size
summary(Model_DhdE)#default is satterthwaite method for degree of fredom. Can't go kenward

sjPlot::plot_model(Model_DhdE, 
                   show.values=TRUE, show.p=TRUE)#Formatted plot of effect sizes:

model_summary_DhdE<-sjPlot:: tab_model(Model_DhdE)#creates nice tables of model summary outputs
model_summary_DhdE


##type II ANCOVA
anova(Model_DhdE, type=2)
#Type II Analysis of Variance Table with Satterthwaite's method
#                           Sum Sq Mean Sq NumDF  DenDF F value    Pr(>F) 
#developmental_stage        4.2847  4.2847     1 18.844 24.3215 9.476e-05 ***
#SVL_cm                     0.3519  0.3519     1 17.462  1.9977 0.1751128
#developmental_stage:SVL_cm 3.6342  3.6342     1 18.469 20.6290 0.0002379 ***
#significant interaction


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
pred2_DhdE <- pred_DhdE %>%
  left_join(bounds, by = c("group" = "developmental_stage")) %>%
  filter(x >= xmin & x <= xmax)


#shape des points en fonction de l'individus
shapes <- c(0, 1, 2, 3, 4, 5, 6, 8, 15, 16, 17, 18, 7, 9, 10, 11, 12, 13, 14)

regression_DhdE<-ggplot() +
  geom_point(data = data_log,
             aes(x = SVL_cm, y = DhdE_ms,
                 color = developmental_stage,
                 shape = ind),
             alpha = 0.8, size = 2.5) +
  
  geom_line(data = pred2_DhdE,
            aes(x = x, y = predicted, color = group),
            size = 1.2) +
  
  geom_ribbon(data = pred2_DhdE,
              aes(x = x, ymin = conf.low, ymax = conf.high, fill = group),
              alpha = 0.2) +
  
  scale_color_manual(values = c("Larva" = "#8B3A3A",
                                "Metamorph" = "#0072B2")) +
  
  scale_fill_manual(values = c("Larva" = "#8B3A3A",
                               "Metamorph" = "#0072B2")) +
  
  scale_shape_manual(values = shapes) +
  
  labs(x = "SVL log1p",y = "DhdE log1p",title = "Duration of hyoid elevation (DhdE) relative to size") +
  
  theme_classic()
regression_DhdE


##Equations

#slopes
slopes_DhdE <- emtrends(Model_DhdE, ~ developmental_stage, var = "SVL_cm", lmer.df = "satterthwaite")
#As the interaction term between SVL and developmental stage is significant,emtrends() permits to estimate and compare the trends which are depending on the developmental stage 
summary(slopes_DhdE, infer = TRUE)
#developmental_stage SVL_cm.trend   SE   df lower.CL upper.CL t.ratio p.value
#Larva                      0.588 1.44 17.3    -2.44     3.62   0.409  0.6875
#Metamorph                -10.564 1.99 19.1   -14.73    -6.40  -5.306 <0.0001
#Degrees-of-freedom method: satterthwaite
#Confidence level used: 0.95 

#intercepts
emmeans(Model_DhdE,
        ~ developmental_stage,
        at = list(SVL_cm = 0), lmer.df = "satterthwaite")
#developmental_stage emmean   SE   df lower.CL upper.CL
#Larva                 3.84 1.68 17.3    0.298     7.37
#Metamorph            25.84 4.13 19.1   17.192    34.49
#Degrees-of-freedom method: satterthwaite
#Confidence level used: 0.95 



###DG_ms###################################################################


##fit the data to a mixed model with random effects for ind and taking into account the interaction
Model_DG <- lmer(DG_ms ~ developmental_stage*SVL_cm + (1 | ind), data = data_log, REML=FALSE)


##verification of residuals normality
ggqqplot(residuals(Model_DG))


##summary model and effect size
summary(Model_DG)#default is satterthwaite method for degree of fredom. Can't go kenward

sjPlot::plot_model(Model_DG, 
                   show.values=TRUE, show.p=TRUE)#Formatted plot of effect sizes:

model_summary_DG<-sjPlot:: tab_model(Model_DG)#creates nice tables of model summary outputs
model_summary_DG


##type II ANCOVA
anova(Model_DG, type=2)
#Type II Analysis of Variance Table with Satterthwaite's method
#                            Sum Sq Mean Sq NumDF  DenDF F value    Pr(>F)
#developmental_stage        2.37224 2.37224     1 23.218 41.9483 1.252e-06 ***
#SVL_cm                     0.13138 0.13138     1 16.418  2.3233    0.1465
#developmental_stage:SVL_cm 2.31926 2.31926     1 21.249 41.0114 2.261e-06 ***
#significant interaction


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
pred2_DG <- pred_DG %>%
  left_join(bounds, by = c("group" = "developmental_stage")) %>%
  filter(x >= xmin & x <= xmax)

#shape for each individual
shapes <- c(0, 1, 2, 3, 4, 5, 6, 8, 15, 16, 17, 18, 7, 9, 10, 11, 12, 13, 14)

regression_DG<-ggplot() +
  geom_point(data = data_log,
             aes(x = SVL_cm, y = DG_ms,
                 color = developmental_stage,
                 shape = ind),
             alpha = 0.8, size = 2.5) +
  
  geom_line(data = pred2_DG,
            aes(x = x, y = predicted, color = group),
            size = 1.2) +
  
  geom_ribbon(data = pred2_DG,
              aes(x = x, ymin = conf.low, ymax = conf.high, fill = group),
              alpha = 0.2) +
  
  scale_color_manual(values = c("Larva" = "#8B3A3A",
                                "Metamorph" = "#0072B2")) +
  
  scale_fill_manual(values = c("Larva" = "#8B3A3A",
                               "Metamorph" = "#0072B2")) +
  
  scale_shape_manual(values = shapes) +
  
  
  labs(x = "SVL log1p",y = "DG log1p",title = "Duration of the gape (DG) relative to size") +
  
  theme_classic()
regression_DG

##Equations

#slopes
slopes_DG <- emtrends(Model_DG, ~ developmental_stage, var = "SVL_cm", lmer.df = "satterthwaite")
#As the interaction term between SVL and developmental stage is significant,emtrends() permits to estimate and compare the trends which are depending on the developmental stage 
summary(slopes_DG, infer = TRUE)
#developmental_stage SVL_cm.trend    SE   df lower.CL upper.CL t.ratio p.value
#Larva                       1.24 0.333 15.5    0.533     1.95   3.724  0.0019
#Metamorph                  -2.67 0.512 24.6   -3.724    -1.61  -5.217 <0.0001
#Degrees-of-freedom method: satterthwaite
#Confidence level used: 0.95 

#intercepts
emmeans(Model_DG,
        ~ developmental_stage,
        at = list(SVL_cm = 0), lmer.df = "satterthwaite")
#developmental_stage emmean   SE   df lower.CL upper.CL
#Larva                 2.49 0.39 15.6     1.66     3.32
#Metamorph             9.82 1.06 24.6     7.63    12.01
#Degrees-of-freedom method: satterthwaite
#Confidence level used: 0.95 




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

# Display in two columns and four rows
ggarrange(
  p1, p2,
  p3, p4,
  p5, p6,
  p7, p8,
  p9, p10,
  ncol = 2, nrow = 5
)



###Figure 2: Buccal expansion metrics and angle.

p1 <- regression_MG + theme(legend.position = "none")
p2 <- regression_MGA + theme(legend.position = "none")
p3 <- regression_Mhd + theme(legend.position = "none")


layout <- "
AB
CL
"

figure2 <- p1 + p2 + p3 + guide_area() +
  plot_layout(design = layout, guides = "collect") +
  theme(legend.position = "right")
figure2



###Figure legend
legend <- get_legend(regression_MGA)
legend_figure2<-plot_grid(legend)
legend_figure2



###Figure 3: Suction movement duration 
regression_TMG+ theme(legend.position = "none")
regression_JCD+ theme(legend.position = "none")
regression_DG+ theme(legend.position = "none")
regression_TMhd+ theme(legend.position = "none")
regression_DhdE+ theme(legend.position = "none")
regression_PCD+ theme(legend.position = "none")



###Figure 4: head angle
regression_MHA+ theme(legend.position = "none")



