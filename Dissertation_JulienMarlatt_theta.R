# checking to see if forage quality is available for both treatments
forage_quality_Iceland_a <- forage_quality %>%
  filter(COUNTRY == "Iceland_a")
#View(forage_quality_Iceland_a)

par(mfrow = c(1,1))
par(mfrow = c(2,2))
par(mfrow = c(1,2))

theme.ts <- theme(
  axis.title.x=element_text(angle = 0, color='black', face='bold', size = 11),
  axis.title.y=element_text(color='black', face='bold', size = 11),
  axis.text.x = element_text(color = 'black', size = 11),
  axis.text.y = element_text(color = 'black'),
  title = element_text(angle = 0, color='black', face='bold', size = 12)
)

# ----------------------------------------------------------------------------------------------------
# --------------------------------------- LIBRARIES --------------------------------------------------
# ----------------------------------------------------------------------------------------------------

# Uploading some libraries that I'll use in my data analysis
install.packages("DImodels")
library(DImodels)
library(DImodelsVis)
library(readr)
library(tidyverse)
library(statsr)
library(gridExtra)
library(MASS)
library(car)
library(nlme)
library(lme4)
library(gridExtra)
library(MuMIn)
setwd("Documents/Trinity/Research/Data")

# ----------------------------------------------------------------------------------------------------
# ---------------------------------------- DATA SETUP ------------------------------------------------
# ----------------------------------------------------------------------------------------------------

# Importing data sets
site.iceland <- read.csv("Agrodiversity-Study-Site-Info_Iceland_a.csv")
#View(site.iceland)

iceland <- read.csv("Agrodiversity-Study-Biomass_Iceland_a.csv")
#View(iceland)

site_info <- read.csv("site_info.csv")
#View(site_info)

# Creating a new data frames that are a subset of the original data set for each year of harvest
# View(iceland.year1)
iceland.year1 <- iceland %>%
  filter(YEAR == 2003)
str(iceland.year1)

iceland.year2 <- iceland %>%
  filter(YEAR == 2004)
str(iceland.year2)

iceland.year3 <- iceland %>%
  filter(YEAR == 2005)
str(iceland.year3)

# Creating a new data frames from the yearly subset, summing the total yield per plot, 
# and changing some value types for future analyses
# View(iceland.year1.plot.totals)
iceland.year1.plot.totals <- iceland.year1 %>%
  dplyr::group_by(PLOT) %>%
  dplyr::mutate(HARV_YIELD_YEAR_TOTAL = sum(HARV_YIELD),
                PLOT = as.character(PLOT),
                #DENS = case_when(DENS == "High" ~ 1, .default = -1),
                DENS = as.factor(DENS),
                E = as.factor(E),
                HARVEST = as.character(HARVEST),
                PLOT_TYPE = case_when(E == 0 ~ "Monoculture", .default = "Mixture"),
                TREAT = case_when(TREAT == 2 ~ "High", .default = "Low"),
                TREAT = as.factor(TREAT)) %>%
  ungroup(PLOT)
str(iceland.year1.plot.totals)

iceland.year2.plot.totals <- iceland.year2 %>%
  dplyr::group_by(PLOT) %>%
  dplyr::mutate(HARV_YIELD_YEAR_TOTAL = sum(HARV_YIELD),
                PLOT = as.character(PLOT),
                #DENS = case_when(DENS == "High" ~ 1, .default = -1),
                DENS = as.factor(DENS),
                #E = as.factor(E),
                HARVEST = as.character(HARVEST),
                PLOT_TYPE = case_when(E == 0 ~ "Monoculture", .default = "Mixture"),
                TREAT = case_when(TREAT == 2 ~ "High", .default = "Low"),
                TREAT = as.factor(TREAT)) %>%
  ungroup(PLOT)
str(iceland.year1.plot.totals)

iceland.year3.plot.totals <- iceland.year3 %>%
  dplyr::group_by(PLOT) %>%
  dplyr::mutate(HARV_YIELD_YEAR_TOTAL = sum(HARV_YIELD),
                PLOT = as.character(PLOT),
                #DENS = case_when(DENS == "High" ~ 1, .default = -1),
                DENS = as.factor(DENS),
                #E = as.factor(E),
                HARVEST = as.character(HARVEST),
                PLOT_TYPE = case_when(E == 0 ~ "Monoculture", .default = "Mixture"),
                TREAT = case_when(TREAT == 2 ~ "High", .default = "Low"),
                TREAT = as.factor(TREAT)) %>%
  ungroup(PLOT)
str(iceland.year1.plot.totals)

#reorder the factor levels of E from 0 -> 1
iceland.year1.plot.totals$E <- factor(iceland.year1.plot.totals$E, levels = c("0", "0.64","0.88","1"))

# ----------------------------------------------------------------------------------------------------
# ---------------------------------------- EXPLORATION -----------------------------------------------
# ----------------------------------------------------------------------------------------------------

###################################
########## START: IN USE ##########
# boxplot yield by treatment to see if level may have an impact on yield
boxplot.TREAT <- ggplot(data = iceland.year1.plot.totals, mapping = aes(x = TREAT, y = HARV_YIELD_YEAR_TOTAL)) +
  geom_boxplot() +
  ggtitle("Biomass Yield by Cutting Frequency") +
  labs(
    y = expression(bold("Biomass Yield (t ha"^-1*")")),
    x = "Cutting Frequency") +
  theme_classic() +
  theme.ts
## Answer: Treat 0 seems to have higher yield than treatment 1

# boxplot yield by treatment to see if plot type may have an impact on yield
boxplot.PLOTTYPE <- ggplot(data = iceland.year1.plot.totals, mapping = aes(x = PLOT_TYPE, y = HARV_YIELD_YEAR_TOTAL)) +
  geom_boxplot() +
  ggtitle("Biomass Yield by Plot Type") +
  labs(
    y = expression(bold("Biomass Yield (t ha"^-1*")")),
    x = "Plot Type") +
  theme_classic() +
  theme.ts
## Answer: Mean yield from mixtures seems higher than mean yield from monocultures

grid.arrange(boxplot.TREAT, boxplot.PLOTTYPE, ncol = 2)

# boxplot yield by Evenness and Treat to see if level may have an impact on yield for different Evenness levels
ggplot(data = iceland.year1.plot.totals, mapping = aes(x = E, y = HARV_YIELD_YEAR_TOTAL, colour = TREAT)) +
  geom_boxplot() +
  ggtitle("Biomass Yield and Evenness Level, by Cutting Frequency Treatment") +
  labs(
    y = expression(bold("Biomass Yield (t ha"^-1*")")),
    x = "Evenness Level (E)",
    colour = "Cutting Frequency") +
  theme_classic() +
  theme.ts
## Answer: Treat 1 seems to underperform at all levels. Note: 0.88 evenness does not have any Treat = 1 plots

# scatterplot yield by treatment to see if level may have an impact on yield
ggplot(data = iceland.year1.plot.totals, mapping = aes(x = TREAT, y = HARV_YIELD_YEAR_TOTAL, group = PLOT)) +
  geom_point() +
  ggtitle("Plot Yields by Cutting Frequency") +
  labs(
    y = expression(bold("Biomass Yield (t ha"^-1*")")),
    x = "Cutting Frequency") +
  theme_classic() +
  theme.ts
## Answer: Treat 0 seems to have higher yield than treatment 1
########## END: IN USE ##########
#################################

# check the distribution of the response variable
hist(iceland.year1.plot.totals$HARV_YIELD_YEAR_TOTAL, fill = iceland.year1.plot.totals$TREAT)
ggplot(data = iceland.year1.plot.totals, mapping = aes(x = HARV_YIELD_YEAR_TOTAL, fill = TREAT)) +
  geom_histogram(bins = 10)
# normally distributed, continuous variable <-- linear model OK

# boxplot yield by plot type and Treat to see if treatment may have an impact on yield for different treatments
ggplot(data = iceland.year1.plot.totals, mapping = aes(x = PLOT_TYPE, y = HARV_YIELD_YEAR_TOTAL, colour = TREAT)) +
  geom_boxplot()
## Answer: Treat 1 seems to underperform for mixtures and monocultures

# boxplot yield by Evenness to see if level may have an impact on yield
ggplot(data = iceland.year1.plot.totals, mapping = aes(x = E, y = HARV_YIELD_YEAR_TOTAL)) +
  geom_boxplot()
## Answer: 0 Eveness (monocultre) seems to have lowest yield. Others seem even

# ------------------------------- Transgressive Overyielding -----------------------------------------

#creating tables to analyse transgressive overyielding (analysis done in google sheets)
iceland.year1.TO <- iceland.year1 %>%
  group_by(PLOT) %>%
  mutate(PLOT_TYPE = case_when(E == 0 ~ "Monoculture", .default = "Mixture"),
         TOTAL_YIELD = sum(HARV_YIELD)) %>%
  dplyr::distinct(PLOT, PLOT_TYPE, TREAT, TOTAL_YIELD, NH)
write.csv(iceland.year1.TO, file = "iceland.year1.TO.csv")
  
iceland.year2.TO <- iceland.year2 %>%
  group_by(PLOT) %>%
  mutate(PLOT_TYPE = case_when(E == 0 ~ "Monoculture", .default = "Mixture"),
         TOTAL_YIELD = sum(HARV_YIELD)) %>%
  dplyr::distinct(PLOT, PLOT_TYPE, TREAT, TOTAL_YIELD, NH)
write.csv(iceland.year2.TO, file = "iceland.year2.TO.csv")

iceland.year3.TO <- iceland.year3 %>%
  group_by(PLOT) %>%
  mutate(PLOT_TYPE = case_when(E == 0 ~ "Monoculture", .default = "Mixture"),
         TOTAL_YIELD = sum(HARV_YIELD)) %>%
  dplyr::distinct(PLOT, PLOT_TYPE, TREAT, TOTAL_YIELD, NH)
write.csv(iceland.year3.TO, file = "iceland.year3.TO.csv")

iceland.TO <- iceland %>%
  group_by(PLOT) %>%
  mutate(PLOT_TYPE = case_when(E == 0 ~ "Monoculture", .default = "Mixture"),
         TOTAL_YIELD = sum(HARV_YIELD)) %>%
  dplyr::distinct(PLOT, PLOT_TYPE, TREAT, TOTAL_YIELD, NH)
write.csv(iceland.TO, file = "iceland.TO.csv")

View(iceland)

# ----------------------------------------------------------------------------------------------------
# ------------------------------------ ANOVA / INTERACTION -------------------------------------------
# ----------------------------------------------------------------------------------------------------

# interaction between TREAT and E
m.anova.1 <- aov(HARV_YIELD_YEAR_TOTAL ~ TREAT + E + TREAT:E, data = iceland.year1.plot.totals)
summary(m.anova.1)
## RESULTS ANOVA
# TREAT and E have significant impact

# interaction between TREAT and Monoculture/Mixture
m.anova.2 <- aov(HARV_YIELD_YEAR_TOTAL ~ TREAT + PLOT_TYPE + TREAT:PLOT_TYPE, data = iceland.year1.plot.totals)
summary(m.anova.2)
## RESULTS ANOVA
# TREAT and PLOT_TYPE have significant impact
# There is no interaction between TREAT and PLOT_TYPE

# residuals checks
plot(m.anova.2) #constant variance looks ok
leveneTest(HARV_YIELD_YEAR_TOTAL ~ TREAT, data = iceland.year1.plot.totals) #p-value: 0.002442 (non-constant variance)
leveneTest(HARV_YIELD_YEAR_TOTAL ~ PLOT_TYPE, data = iceland.year1.plot.totals) #p-value: 0.6522 (constant variance)

hist(m.anova.2$residuals) #normal distribution of errors
shapiro.test(m.anova.2$residuals) #p-value = 0.1605

# ----------------------------------------------------------------------------------------------------
# ------------------------------------------ DI Models -----------------------------------------------
# ----------------------------------------------------------------------------------------------------

AIC(m.DI.FULL,m.DIavg,m.DIfun) #AIC is lowest for functional interaction --> 279.8999
AICc(m.DI.FULL,m.DIavg,m.DIfun) #AICc is lowest for functional interaction --> 285.5082

# --------------------------------------- DI Evenness Model ------------------------------------------

# DI Evenness model (base maodel - no treatment)
m.DI.E.base <- lm(HARV_YIELD_YEAR_TOTAL ~ 0 + G1 + G2 + L1 + L2 + as.numeric(E) + I(as.numeric(E)^2),
                data = iceland.year1.plot.totals)
summary(m.DI.E.base)

# DI Evenness model (crossed with treatment)
m.DI.E <- lm(HARV_YIELD_YEAR_TOTAL ~ 0 + TREAT:(G1 + G2 + L1 + L2 + as.numeric(E) + I(as.numeric(E)^2)),
           data = iceland.year1.plot.totals)
summary(m.DI.E)

m.DI.E.2 <- lm(HARV_YIELD_YEAR_TOTAL ~ 0 + TREAT:(G1 + G2 + L1 + L2 + as.numeric(E)),
             data = iceland.year1.plot.totals)
summary(m.DI.E.2)

AIC(m.DI.E, m.DI.E.2) #<-- quadratic model is better for evenness

# ---------------------------------- DI Pairwise interaction -----------------------------------------

#prep table for full pairwise interaction
iceland.year1.plot.totals.full <- iceland.year1 %>%
  dplyr::group_by(PLOT) %>%
  dplyr::mutate(HARV_YIELD_YEAR_TOTAL = sum(HARV_YIELD),
                PLOT = as.character(PLOT),
                DENS = as.factor(DENS),
                HARVEST = as.character(HARVEST),
                PLOT_TYPE = case_when(E == 0 ~ "monoculture", .default = "mixture"),
                TREAT = case_when(TREAT == 2 ~ "High", .default = "Low"),
                TREAT = as.factor(TREAT),
                sumINT = G1*G2 + G1*L1 + G1*L2 + G2*L1 + G2*L2 + L1*L2,
                GRASS = G1*G2,
                LEGUME = L1*L2,
                sumGRASSLEGUME = (G1+G2) * (L1+L2)) %>%
  ungroup(PLOT)
# View(iceland.year1.plot.totals.int)

# DI Model Full (base model - pairwise interaction)
m.DI.base <- lm(HARV_YIELD_YEAR_TOTAL ~ 0 + G1 + G2 + L1 + L2
           + (G1:G2) + (G1:L1) + (G1:L2) + (G2:L1) + (G2:L2) + (L1:L2)
           + DENS,
           data = iceland.year1.plot.totals.full)
summary(m.DI.base)

# DI Model Full (crossed with treatment - pairwise interaction)
m.DI.FULL <- lm(HARV_YIELD_YEAR_TOTAL ~  0 
                + TREAT:(G1 + G2 + L1 + L2 + G1:G2 + G1:L1 + G1:L2 + G2:L1 + G2:L2 + L1:L2 + DENS), 
                data = iceland.year1.plot.totals.full)
summary(m.DI.FULL)


m.DI.FULL.2 <- lm(HARV_YIELD_YEAR_TOTAL ~  0 
                + TREAT:(G1 + G2 + L1 + L2 + G1:G2 + G1:L1 + G1:L2 + G2:L1 + DENS) + G2:L2 + L1:L2, 
                data = iceland.year1.plot.totals.full)
summary(m.DI.FULL.2)

# ------------------------------------ DI Average interaction -----------------------------------------

# DI Model species identity effects
m.DI.ID <- lm(HARV_YIELD_YEAR_TOTAL ~ 0 + G1 + G2 + L1 + L2
                + DENS,
                data = iceland.year1.plot.totals.full)
summary(m.DI.ID)

# DI Model species identity effects w/ treatment
m.DI.ID.treat <- lm(HARV_YIELD_YEAR_TOTAL ~ 0 
                + TREAT:(G1 + G2 + L1 + L2 + DENS), 
                data = iceland.year1.plot.totals.full)
summary(m.DI.ID.treat)

anova(m.DI.ID, m.DI.ID.treat) # treatment improves the model

# ------------------------------------ DI Average interaction -----------------------------------------

#prep table for average interaction (add column for sum of all possible interactions)
iceland.year1.plot.totals.int <- iceland.year1 %>%
  dplyr::group_by(PLOT) %>%
  dplyr::mutate(HARV_YIELD_YEAR_TOTAL = sum(HARV_YIELD),
                PLOT = as.character(PLOT),
                DENS = as.factor(DENS),
                HARVEST = as.character(HARVEST),
                PLOT_TYPE = case_when(E == 0 ~ "monoculture", .default = "mixture"),
                TREAT = case_when(TREAT == 2 ~ "High", .default = "Low"),
                TREAT = as.factor(TREAT),
                sumINT = G1*G2 + G1*L1 + G1*L2 + G2*L1 + G2*L2 + L1*L2,
                GRASS = G1*G2,
                LEGUME = L1*L2,
                sumGRASSLEGUME = (G1+G2) * (L1+L2)) %>%
  ungroup(PLOT)
# View(iceland.year1.plot.totals.int)

# DI Model Full (base model - average interaction)
m.DIavg.base <- lm(HARV_YIELD_YEAR_TOTAL ~ 0 + G1 + G2 + L1 + L2 + sumINT,
                data = iceland.year1.plot.totals.int)
summary(m.DIavg.base)

# DI Model Full (crossed with treatment - average interaction)
m.DIavg <- lm(HARV_YIELD_YEAR_TOTAL ~ 0 
              + TREAT:(G1 + G2 + L1 + L2 + sumINT + DENS),
           data = iceland.year1.plot.totals.int)
summary(m.DIavg)

AIC(m.DIavg, m.DIavg.quad) #<-- quadratic model is better for evenness

# ---------------------------------- DI Functional interaction ----------------------------------------

#prep table for functional interaction (add columns for functional groups)
iceland.year1.plot.totals.fun <- iceland.year1 %>%
  dplyr::group_by(PLOT) %>%
  dplyr::mutate(HARV_YIELD_YEAR_TOTAL = sum(HARV_YIELD),
                PLOT = as.character(PLOT),
                DENS = as.factor(DENS),
                HARVEST = as.character(HARVEST),
                PLOT_TYPE = case_when(E == 0 ~ "monoculture", .default = "mixture"),
                TREAT = case_when(TREAT == 2 ~ "High", .default = "Low"),
                TREAT = as.factor(TREAT),
                GRASS = G1*G2,
                LEGUME = L1*L2,
                sumGRASSLEGUME = (G1+G2) * (L1+L2)) %>%
  ungroup(PLOT)
str(iceland.year1.plot.totals.fun)

# DI Model Functional (base model - Functional interactions)
m.DIfun.base <- lm(HARV_YIELD_YEAR_TOTAL ~ 0 + G1 + G2 + L1 + L2 + GRASS + LEGUME + sumGRASSLEGUME + DENS,
                   data = iceland.year1.plot.totals.fun)
summary(m.DIfun.base)

# DI Model Functional (crossed with treatment - Functional interactions)
m.DIfun <- lm(HARV_YIELD_YEAR_TOTAL ~ 0 
              + TREAT:(G1 + G2 + L1 + L2 + GRASS + LEGUME + sumGRASSLEGUME + DENS),
              data = iceland.year1.plot.totals.fun)
summary(m.DIfun)

# -- REMOVED MULTICOLINEAR VARIABLES --
# m.DIfun.2 <- lm(HARV_YIELD_YEAR_TOTAL ~ 0 + TREAT:(G1 + G2 + L1 + L2 + GRASS + LEGUME + DENS) + sumGRASSLEGUME,
#                 data = iceland.year1.plot.totals.fun)
# summary(m.DIfun.2)
plot(m.DIfun)

# ------------------------------------- DI Model PREDICTION -------------------------------------------

iceland.year1.plot.totals$predicted_yield <- predict(m.DI.FULL, iceland.year1.plot.totals)

################################
####### START: IN USE ##########
ggplot(data = iceland.year1.plot.totals, mapping = aes(x = E, group = TREAT)) +
  stat_summary(aes(y = HARV_YIELD_YEAR_TOTAL, colour = TREAT), fun = mean, geom = "point") +
  stat_summary(aes(y = predicted_yield, colour = TREAT), fun = mean, geom = "point") +
  stat_summary(aes(y = HARV_YIELD_YEAR_TOTAL, linetype = "Real Mean", colour = TREAT), fun = mean, geom = "line") +
  stat_summary(aes(y = predicted_yield, linetype = "Predicted Mean", colour = TREAT), fun = mean, geom = "line") +
  geom_point(aes(y = HARV_YIELD_YEAR_TOTAL, colour = TREAT, shape = "Individual Plot"), alpha = 0.2) +
  labs(title = "Predicted vs. real mean yield", y = "Mean Yield", x = "Evenness") +
  scale_y_continuous(breaks = seq(0, 6, by = .5)) +
  ggtitle("Predicted Mean Total Biomass vs. Real Mean Total Biomass") +
  labs(
    y = expression(bold("Biomass Yield (t ha"^-1*")")),
    x = "Evenness Level (E)",
    colour = "Cutting Frequency",
    linetype = "Mean Total Biomass Yield",
    shape = "Real Plot Biomass Yield") +
  theme_classic() +
  theme.ts

# Visualizing the predicted yield with pie charts representing the relative abundance of each species per plot
plot_data <- gradient_change_data(data = iceland.year1.plot.totals.fun,
                                  prop = c("G1", "G2", "L1", "L2"),
                                  gradient = "evenness",
                                  prediction = TRUE,
                                  model = m.DIfun.quad)

plot_data <- plot_data %>% 
  rename(`Cutting_Frequency` = TREAT)

gradient_change_plot(data = plot_data,
                     facet_var = "Cutting_Frequency") +
  ggtitle("Predicted Biomass Yield by Species Composition and Evenness") +
  labs(
    y = expression(bold("Predicted Biomass Yield (t ha"^-1*")")),
    x = "Evenness Level (E)") +
  theme_classic() +
  theme(
    panel.border = element_rect(colour = "black", fill = NA, size = 0.5), 
    strip.background = element_rect(colour = "black", fill = "NA")
  ) +
  theme.ts
####### END: IN USE ##########
##############################

# checking predicted yield of 0.64
iceland.year1.plot.totals %>%
  dplyr::group_by(YEAR) %>%
  dplyr::filter(E == 1, TREAT == "Low") %>%
  dplyr::distinct(PLOT, G1, G2, L1, L2, E, DENS, predicted_yield, HARV_YIELD_YEAR_TOTAL)

# Table of predicted and real means per Evenness by treat
iceland.year1.plot.totals %>%
  dplyr::select(E, TREAT, predicted_yield, HARV_YIELD_YEAR_TOTAL) %>%
  dplyr::group_by(E, TREAT) %>%
  dplyr::summarise(ybarhat = mean(predicted_yield),
                   ybar = mean(HARV_YIELD_YEAR_TOTAL)) %>%
  dplyr::mutate(diff.perc = ((ybarhat-ybar)/ybar)*100)

# Table of avg treat yield difference
iceland.year1.plot.totals %>%
  dplyr::group_by(TREAT) %>%
  dplyr::summarise(ybarhat = mean(predicted_yield),
                   ybar = mean(HARV_YIELD_YEAR_TOTAL))
((5.12-3.99)/3.99)*100

iceland.year1.plot.totals %>%
  dplyr::group_by(PLOT_TYPE) %>%
  dplyr::summarise(ybarhat = mean(predicted_yield),
                   ybar = mean(HARV_YIELD_YEAR_TOTAL))
((5.04-3.75)/3.75)*100

# ----------------------------------------------------------------------------------------------------
# ------------------------------------ DI Model - 3 YEARS --------------------------------------------
# ----------------------------------------------------------------------------------------------------

# Creating a new data frame for all years, summing the total yield per year per plot, 
# and changing some value types for future analyses
# View(iceland.plot.totals)
iceland.plot.totals <- iceland %>%
  dplyr::group_by(PLOT, YEAR) %>%
  dplyr::mutate(HARV_YIELD_YEAR_TOTAL = sum(HARV_YIELD),
                YEAR = as.character(YEAR),
                YEARN = as.factor(YEARN),
                PLOT = as.character(PLOT),
                HARVEST = as.character(HARVEST),
                PLOT_TYPE = case_when(E == 0 ~ "Monoculture", .default = "Mixture"),
                TREAT = case_when(TREAT == 2 ~ "High", .default = "Low"),
                TREAT = as.factor(TREAT),
                sumINT = G1*G2 + G1*L1 + G1*L2 + G2*L1 + G2*L2 + L1*L2,
                GRASS = G1*G2,
                LEGUME = L1*L2,
                sumGRASSLEGUME = (G1+G2) * (L1+L2)) %>%
  ungroup(PLOT, YEAR)
str(iceland.plot.totals)

#reorder the factor levels of E from 0 -> 1
iceland.plot.totals$E <- factor(iceland.plot.totals$E, levels = c("0", "0.64","0.88","1"))

# looking at the average yield per year
iceland.plot.totals %>%
  dplyr::select(YEAR, HARV_YIELD_YEAR_TOTAL) %>%
  dplyr::group_by(YEAR) %>%
  dplyr::summarise(mean(HARV_YIELD_YEAR_TOTAL))
# observation: decrease in year 2, about flat in year 3

# -------------------------------------- Visualizations --------------------------------------------

# visualizing avg yield per year by treatment
ggplot(data = iceland.plot.totals, mapping = aes(x = YEAR, group = TREAT)) +
  stat_summary(aes(y = HARV_YIELD_YEAR_TOTAL, colour = TREAT), fun = mean, geom = "point") +
  stat_summary(aes(y = HARV_YIELD_YEAR_TOTAL, linetype = "real", colour = TREAT), fun = mean, geom = "line") +
  labs(title = "Predicted yield vs real", y = "Yield", x = "Evenness") +
  scale_y_continuous(breaks = seq(0, 6, by = .5))

# visualizing yield per plots year by treatment
ggplot(data = iceland.plot.totals, mapping = aes(x = YEAR)) +
  geom_line(aes(y = HARV_YIELD_YEAR_TOTAL, group = PLOT), alpha = 0.2) +
  stat_summary(aes(y = HARV_YIELD_YEAR_TOTAL, group = 1, colour = TREAT), fun = mean, geom = "line", size = 1.5) +
  facet_grid(~TREAT) +
  labs(title = "Predicted yield vs real", y = "Yield", x = "Year") +
  scale_y_continuous(breaks = seq(0, 6, by = .5))
# Observation: from year 2 to 3, avg yield for treat 2 increases; avg yield for treat 1 decreases

# visualizing mean yield difference between treatments in each year
ggplot(data = iceland.plot.totals, mapping = aes(x = YEAR)) +
  geom_boxplot(aes(y = HARV_YIELD_YEAR_TOTAL, color = TREAT)) +
  facet_grid(~PLOT_TYPE)
# Treatment plots yield match control group in year 3

# visualizing yield per plots year by treatment
iceland.plot.totals %>%
  filter(PLOT_TYPE == "monoculture",
         TREAT == "High") %>%
  ggplot(mapping = aes(x = YEAR)) +
    geom_line(aes(y = HARV_YIELD_YEAR_TOTAL, color = PLOT, group = PLOT)) +
    stat_summary(aes(y = HARV_YIELD_YEAR_TOTAL, group = 1, colour = TREAT), fun = mean, geom = "line", size = 1.5) +
    facet_grid(~DENS) +
    labs(title = "Predicted yield vs real", y = "Yield", x = "Year") +
    scale_y_continuous(breaks = seq(0, 6, by = .5))

# ---------------------------------- Repeated Measures Models ----------------------------------------

# Repeated Measures Models - BASE (no treatment)
m.DI.CS.base <- gls(HARV_YIELD_YEAR_TOTAL ~ 0 + YEARN:(G1 + G2 + L1 + L2)
               + YEARN:((G1:G2) + (G1:L1) + (G1:L2) + (G2:L1) + (G2:L2) + (L1:L2)),
               data = iceland.plot.totals,
               correlation = corCompSymm(form = ~YEARN | PLOT/HARVEST),
               method = "REML")
summary(m.DI.CS.base)
getVarCov(m.DI.CS.base)

# ---------------------------------- Species Identity Model ----------------------------------------

# Repeated Measures Models - full interaction
m.DI.id.CS <- gls(HARV_YIELD_YEAR_TOTAL ~ 0 
               + YEARN:TREAT:(G1 + G2 + L1 + L2 + DENS),
               data = iceland.plot.totals,
               correlation = corCompSymm(form = ~YEARN | PLOT/HARVEST),
               method = "REML")
summary(m.DI.id.CS)
getVarCov(m.DI.id.CS)

m.DI.id.UN <- gls(HARV_YIELD_YEAR_TOTAL ~ 0 
               + YEARN:TREAT:(G1 + G2 + L1 + L2 + DENS),
               data = iceland.plot.totals,
               correlation = corSymm(form = ~1 | PLOT/HARVEST),
               weights = varIdent(form = ~ 1 | YEARN),
               method = "REML")
summary(m.DI.id.UN)
getVarCov(m.DI.id.UN)

m.DI.id.AR <- gls(HARV_YIELD_YEAR_TOTAL ~ 0 
               + YEARN:TREAT:(G1 + G2 + L1 + L2 + DENS),
               data = iceland.plot.totals,
               correlation = corAR1(form = ~1 | PLOT/HARVEST),
               method = "REML")
summary(m.DI.id.AR)
getVarCov(m.DI.id.AR)

AIC(m.DI.id.CS, m.DI.id.UN, m.DI.id.AR) # <-- Unstructured (UN) error variance-covariance matrix is best
BIC(m.DI.id.CS, m.DI.id.UN, m.DI.id.AR) # <-- Unstructured (UN) error variance-covariance matrix is best

# ---------------------------------- Full pairwise interaction ----------------------------------------

# Repeated Measures Models - full interaction
m.DI.CS <- gls(HARV_YIELD_YEAR_TOTAL ~ 0 
               + YEARN:TREAT:(G1 + G2 + L1 + L2 + (G1:G2) + (G1:L1) + (G1:L2) + (G2:L1) + DENS)
               + YEARN:((G2:L2) + (L1:L2)),
           data = iceland.plot.totals,
           correlation = corCompSymm(form = ~YEARN | PLOT/HARVEST),
           method = "REML")
summary(m.DI.CS)
getVarCov(m.DI.CS)

m.DI.UN <- gls(HARV_YIELD_YEAR_TOTAL ~ 0 
               + YEARN:TREAT:(G1 + G2 + L1 + L2 + (G1:G2) + (G1:L1) + (G1:L2) + (G2:L1) + DENS)
               + YEARN:((G2:L2) + (L1:L2)),
               data = iceland.plot.totals,
               correlation = corSymm(form = ~1 | PLOT/HARVEST),
               weights = varIdent(form = ~ 1 | YEARN),
               method = "REML")
summary(m.DI.UN)
getVarCov(m.DI.UN)
plot(m.DI.UN)
qqnorm(m.DI.UN)

m.DI.UN.test <- gls(HARV_YIELD_YEAR_TOTAL ~ 0 
               + YEARN:(G1 + G2 + L1 + L2 + (G1:G2) + (G1:L1) + (G1:L2) + (G2:L1) + (G2:L2) + (L1:L2) + DENS + TREAT),
               data = iceland.plot.totals,
               correlation = corSymm(form = ~1 | PLOT/HARVEST),
               weights = varIdent(form = ~ 1 | YEARN),
               method = "REML")

m.DI.UN.diff <- gls(HARV_YIELD_YEAR_TOTAL ~ 0 
               + YEARN:(G1 + G2 + L1 + L2 + (G1:G2) + (G1:L1) + (G1:L2) + (G2:L1) + (G2:L2) + (L1:L2) + DENS)      
               + YEARN:TREAT:(G1 + G2 + L1 + L2 + (G1:G2) + (G1:L1) + (G1:L2) + (G2:L1) + DENS),
               data = iceland.plot.totals,
               correlation = corSymm(form = ~1 | PLOT/HARVEST),
               weights = varIdent(form = ~ 1 | YEARN),
               method = "REML")
summary(m.DI.UN.diff)

m.DI.AR <- gls(HARV_YIELD_YEAR_TOTAL ~ 0 
               + YEARN:TREAT:(G1 + G2 + L1 + L2 + (G1:G2) + (G1:L1) + (G1:L2) + (G2:L1) + DENS)
               + YEARN:((G2:L2) + (L1:L2)),
               data = iceland.plot.totals,
               correlation = corAR1(form = ~1 | PLOT/HARVEST),
               method = "REML")
summary(m.DI.AR)
getVarCov(m.DI.AR)

AIC(m.DI.CS, m.DI.UN, m.DI.AR) # <-- Unstructured (UN) error variance-covariance matrix is best
BIC(m.DI.CS, m.DI.UN, m.DI.AR) # <-- Unstructured (UN) error variance-covariance matrix is best

# ---------------------------------- Functional group effects ----------------------------------------

# Repeated Measures Models - Functional group effects
m.DIfun.CS <- gls(HARV_YIELD_YEAR_TOTAL ~ 0 
                    + YEARN:TREAT:(G1 + G2 + L1 + L2 + GRASS + LEGUME + DENS)
                    + YEARN:sumGRASSLEGUME,
                    data = iceland.plot.totals,
                    correlation = corCompSymm(form = ~YEARN | PLOT/HARVEST),
                    method = "REML")
summary(m.DIfun.CS)
getVarCov(m.DIfun.CS)

m.DIfun.UN <- gls(HARV_YIELD_YEAR_TOTAL ~ 0 
                    + YEARN:TREAT:(G1 + G2 + L1 + L2 + GRASS + LEGUME + DENS)
                    + YEARN:sumGRASSLEGUME,
                    data = iceland.plot.totals,
                    correlation = corSymm(form = ~1 | PLOT/HARVEST),
                    weights = varIdent(form = ~ 1 | YEARN),
                    method = "REML")
summary(m.DIfun.UN)
getVarCov(m.DIfun.UN)

# write.csv(m.DIfun.2.UN$coefficients, "DI_UN.csv")

m.DIfun.AR <- gls(HARV_YIELD_YEAR_TOTAL ~ 0 
                    + YEARN:TREAT:(G1 + G2 + L1 + L2 + GRASS + LEGUME + DENS)
                    + YEARN:sumGRASSLEGUME,
                    data = iceland.plot.totals,
                    correlation = corAR1(form = ~1 | PLOT/HARVEST),
                    method = "REML")
summary(m.DIfun.AR)
getVarCov(m.DIfun.AR)

AIC(m.DIfun.CS, m.DIfun.UN, m.DIfun.AR) # <-- Unstructured (UN) error variance-covariance matrix is best
BIC(m.DIfun.CS, m.DIfun.UN, m.DIfun.AR) # <-- Unstructured (UN) error variance-covariance matrix is best


# ---------------------------------- Average Interaction effect ----------------------------------------

# DI Model Full (base model - average interaction)
m.DIavg.base <- lm(HARV_YIELD_YEAR_TOTAL ~ 0 + G1 + G2 + L1 + L2 + sumINT,
                   data = iceland.year1.plot.totals.int)
summary(m.DIavg.base)

# DI Model Full (crossed with treatment - average interaction)
m.DIavg.CS <- gls(HARV_YIELD_YEAR_TOTAL ~ 0 + TREAT:(G1 + G2 + L1 + L2 + sumINT + DENS),
                  data = iceland.plot.totals,
                  correlation = corCompSymm(form = ~YEARN | PLOT/HARVEST),
                  method = "REML")
summary(m.DIavg.CS)
getVarCov(m.DIavg.CS)

m.DIavg.UN <- gls(HARV_YIELD_YEAR_TOTAL ~ 0 + TREAT:(G1 + G2 + L1 + L2 + sumINT + DENS),
                  data = iceland.plot.totals,
                  correlation = corCompSymm(form = ~YEARN | PLOT/HARVEST),
                  weights = varIdent(form = ~ 1 | YEARN),
                  method = "REML")
summary(m.DIavg.UN)
getVarCov(m.DIavg.UN)

m.DIavg.AR <- gls(HARV_YIELD_YEAR_TOTAL ~ 0 + TREAT:(G1 + G2 + L1 + L2 + sumINT + DENS),
              data = iceland.plot.totals,
              correlation = corAR1(form = ~1 | PLOT/HARVEST),
              method = "REML")
summary(m.DIavg.AR)
getVarCov(m.DIavg.AR)

AIC(m.DIavg.CS, m.DIavg.UN, m.DIavg.AR) # <-- Unstructured (UN) error variance-covariance matrix is best
BIC(m.DIavg.CS, m.DIavg.UN, m.DIavg.AR) # <-- Unstructured (UN) error variance-covariance matrix is best

# ---------------------------------- ML selection ----------------------------------------

m.DI.id.UN.ML <- gls(HARV_YIELD_YEAR_TOTAL ~ 0 
                  + YEARN:TREAT:(G1 + G2 + L1 + L2 + DENS),
                  data = iceland.plot.totals,
                  correlation = corSymm(form = ~1 | PLOT/HARVEST),
                  weights = varIdent(form = ~ 1 | YEARN),
                  method = "ML")
summary(m.DI.id.UN.ML)

m.DIavg.UN.ML <- gls(HARV_YIELD_YEAR_TOTAL ~ 0 + YEARN:TREAT:(G1 + G2 + L1 + L2 + sumINT + DENS),
                  data = iceland.plot.totals,
                  correlation = corCompSymm(form = ~YEARN | PLOT/HARVEST),
                  weights = varIdent(form = ~ 1 | YEARN),
                  method = "ML")
summary(m.DIavg.UN.ML)

m.DIfun.UN.ML <- gls(HARV_YIELD_YEAR_TOTAL ~ 0 
                    + YEARN:TREAT:(G1 + G2 + L1 + L2 + GRASS + LEGUME + DENS)
                    + YEARN:sumGRASSLEGUME,
                    data = iceland.plot.totals,
                    correlation = corSymm(form = ~1 | PLOT/HARVEST),
                    weights = varIdent(form = ~ 1 | YEARN),
                    method = "ML")
summary(m.DIfun.UN.ML)

m.DI.UN.ML <- gls(HARV_YIELD_YEAR_TOTAL ~ 0 
                  + YEARN:TREAT:(G1 + G2 + L1 + L2 + (G1:G2) + (G1:L1) + (G1:L2) + (G2:L1) + DENS)
                  + YEARN:((G2:L2) + (L1:L2)),
               data = iceland.plot.totals,
               correlation = corSymm(form = ~1 | PLOT/HARVEST),
               weights = varIdent(form = ~ 1 | YEARN),
               method = "ML")
summary(m.DI.UN.ML)

m.DI.id.UN.ML.add <- gls(HARV_YIELD_YEAR_TOTAL ~ 0 
                     + YEARN:(G1 + G2 + L1 + L2 + DENS + TREAT),
                     data = iceland.plot.totals,
                     correlation = corSymm(form = ~1 | PLOT/HARVEST),
                     weights = varIdent(form = ~ 1 | YEARN),
                     method = "ML")

m.DIavg.UN.ML.add <- gls(HARV_YIELD_YEAR_TOTAL ~ 0 + YEARN:(G1 + G2 + L1 + L2 + sumINT + DENS + TREAT),
                     data = iceland.plot.totals,
                     correlation = corCompSymm(form = ~YEARN | PLOT/HARVEST),
                     weights = varIdent(form = ~ 1 | YEARN),
                     method = "ML")

m.DIfun.UN.ML.add <- gls(HARV_YIELD_YEAR_TOTAL ~ 0 
                     + YEARN:(G1 + G2 + L1 + L2 + GRASS + LEGUME + sumGRASSLEGUME + DENS + TREAT),
                     data = iceland.plot.totals,
                     correlation = corSymm(form = ~1 | PLOT/HARVEST),
                     weights = varIdent(form = ~ 1 | YEARN),
                     method = "ML")

m.DI.UN.ML.add <- gls(HARV_YIELD_YEAR_TOTAL ~ 0 
                    + YEARN:(G1 + G2 + L1 + L2 + (G1:G2) + (G1:L1) + (G1:L2) + (G2:L1) + (G2:L2) + (L1:L2) + DENS + TREAT),
                    data = iceland.plot.totals,
                    correlation = corSymm(form = ~1 | PLOT/HARVEST),
                    weights = varIdent(form = ~ 1 | YEARN),
                    method = "ML")

AIC(m.DI.UN.ML.add, m.DIfun.UN.ML.add, m.DIavg.UN.ML.add, m.DI.id.UN.ML.add) # <-- Full pairwise model has lowest AIC: 411.5924

# ------------------------------------- Goodness of fit tests ---------------------------------------

AIC(m.DI.id.UN.ML, m.DIavg.UN.ML, m.DIfun.UN.ML, m.DI.UN.ML) # <-- Full pairwise model has lowest AIC: 411.5924

anova(m.DI.id.UN.ML, m.DIavg.UN.ML) # <-- Additional parameters from the identity effects significantly improves the model
anova(m.DI.id.UN.ML, m.DIfun.UN.ML) # <-- Additional parameters from the functional model significantly improves the model
anova(m.DIfun.UN.ML, m.DI.UN.ML) # <-- Additional parameters from the full pairwise model significantly improves the model

# -------------------------------- DI Model Repeated PREDICTION -------------------------------------
iceland.plot.totals %>% filter(E == 0) %>% View()
iceland.plot.totals$predicted_yield <- predict(m.DI.UN, iceland.plot.totals)
p <- predict(m.DI.UN, iceland.plot.totals, se.fit=TRUE)
iceland.plot.totals$se.fit <- p$se.fit


iceland.plot.totals.means <- iceland.plot.totals %>%
  group_by(PLOT_TYPE, TREAT, YEARN) %>%
  summarise(predicted_mean = mean(predicted_yield),
            real_mean = mean(HARV_YIELD_YEAR_TOTAL))
#write_csv(iceland.plot.totals.means, file = 'iceland.plot.totals.means.csv')



iceland.plot.totals.barplot <- iceland.plot.totals %>%
  filter(E != 0.88,
         DENS == "High") %>%
  distinct(PLOT, G1, G2, L1, L2, E, PLOT_TYPE, TREAT, YEARN, predicted_yield, se.fit)

ggplot(data = iceland.plot.totals.barplot, mapping = aes(x = PLOT, y = predicted_yield, fill = YEARN)) +
  geom_bar(stat = "identity", position = position_stack(reverse = TRUE)) +
  scale_x_discrete(labels = c("1" = "G1_dom", 
                              "2" = "G2_dom",
                              "3" = "L1_dom",
                              "4" = "L2_dom",
                              "5" = "Cent",
                              "31" = "G1_dom", 
                              "32" = "G2_dom",
                              "33" = "L1_dom",
                              "34" = "L2_dom",
                              "35" = "Cent",
                              "12" = "G1_mono", 
                              "13" = "G2_mono",
                              "14" = "L1_mono",
                              "15" = "L2_mono",
                              "36" = "G1_mono", 
                              "37" = "G2_mono",
                              "38" = "L1_mono",
                              "39" = "L2_mono")) +
  facet_grid(~PLOT_TYPE + TREAT, scales = "free_x", drop = TRUE, labeller = as_labeller(c("Low" = "Cutting Frequency: Low", 
                                                                                          "High" = "Cutting Frequency: High",
                                                                                          "mixture" = "Mixture",
                                                                                          "monoculture" = "Monoculture"))) +
  guides(fill = guide_legend(reverse = TRUE)) +
  labs(
    title = "Predicted Biomass Yield of Select Communities by Cutting Regime (3 years)",
    y = expression(bold("Biomass Yield (t ha"^-1*")")),
    x = "Communities", 
    fill = "Year of Yield") +
  theme_classic() +
  theme(
    panel.border = element_rect(colour = "black", fill = NA, size = 0.5), 
    strip.background = element_rect(colour = "black", fill = "NA"),
    axis.text.x = element_text(angle = 45, vjust = 1, hjust=1)
  ) +
  theme.ts

iceland.plot.totals.barplot %>%
  filter(PLOT == 12,
         YEARN == 1) %>%
ggplot(mapping = aes(x = PLOT, y = predicted_yield)) +
  geom_bar(stat = "identity", fill = "turquoise3", color = "black") +
  scale_x_discrete(labels = c("12" = "G1")) +
  geom_text(
    aes(label = round(predicted_yield,2)), 
    position = position_stack(vjust = 0.5), 
    color = "black", 
    size = 3) +
  theme_classic() +
  theme(
    panel.border = element_rect(colour = "black", fill = NA, size = 0.5), 
    strip.background = element_rect(colour = "black", fill = "NA"),
    axis.text.x = element_text(angle = 45, vjust = 1, hjust=1, size = 10),
    axis.title = element_blank()
  ) +
  ylim(0,7)

iceland.plot.totals.barplot %>%
  filter(PLOT == 36,
         YEARN == 1) %>%
  ggplot(mapping = aes(x = PLOT, y = predicted_yield)) +
  geom_bar(stat = "identity", fill = "turquoise3", color = "black") +
  scale_x_discrete(labels = c("36" = "G1")) +
  geom_text(
    aes(label = round(predicted_yield,2)), 
    position = position_stack(vjust = 0.5), 
    color = "black", 
    size = 3) +
  theme_classic() +
  theme(
    panel.border = element_rect(colour = "black", fill = NA, size = 0.5), 
    strip.background = element_rect(colour = "black", fill = "NA"),
    axis.text.x = element_text(angle = 45, vjust = 1, hjust=1, size = 10),
    axis.title = element_blank()
  ) +
  ylim(0,7)

new.data <- read_csv("Tables - Sheet11.csv")
#View(new.data)
new.data <- new.data %>%
  dplyr::mutate(YEARN = as.factor(YEARN),
                PLOT = as.character(Plot),
                TREAT = case_when(TREAT == 2 ~ "High", .default = "Low"),
                TREAT = as.factor(TREAT))
new.data$predictedyield <- predict(m.DI.UN, new.data)

#########################
##### START: IN USE #####
ggplot(data = iceland.plot.totals, mapping = aes(x = YEARN, group = TREAT)) +
  stat_summary(aes(y = HARV_YIELD_YEAR_TOTAL, colour = TREAT), fun = mean, geom = "point") +
  stat_summary(aes(y = predicted_yield, colour = TREAT), fun = mean, geom = "point") +
  #stat_summary(aes(y = HARV_YIELD_YEAR_TOTAL, linetype = "Real Mean", colour = TREAT), fun = mean, geom = "line") +
  stat_summary(aes(y = predicted_yield, linetype = "Predicted Mean Yield", colour = TREAT), fun = mean, geom = "line") +
  geom_line(aes(y = HARV_YIELD_YEAR_TOTAL, group = PLOT, color = TREAT, linetype = "True Yield of Plots"), alpha = 0.3) +
  scale_y_continuous(breaks = seq(0, 6, by = .5)) +
  facet_grid(~TREAT, labeller = as_labeller(c("Low" = "Cutting Frequency: Low", 
                                            "High" = "Cutting Frequency: High"))) +
  labs(
    title = "Predicted Mean Total Biomass vs. Real Mean Total Biomass (3 years)",
    y = expression(bold("Biomass Yield (t ha"^-1*")")),
    x = "Year (k)",
    colour = "Cutting Frequency",
    linetype = "Total Biomass Yield") +
  theme_classic() +
  theme(
    panel.border = element_rect(colour = "black", fill = NA, size = 0.5), 
    strip.background = element_rect(colour = "black", fill = "NA")
  ) +
  theme.ts

# gradient prediction plots
plot_data_years <- gradient_change_data(data = iceland.plot.totals,
                                  prop = c("G1", "G2", "L1", "L2"),
                                  gradient = "evenness",
                                  prediction = TRUE,
                                  model = m.DI.UN)
View(plot_data_years)

plot_data_years <- plot_data_years %>% 
  rename(`Year` = YEARN)

highlight_points <- plot_data_years %>% 
  filter(PLOT %in% c("1", "4"),
         Year == 1,
         HARVEST == 1)

highlight_points_high <- plot_data_years %>% 
  filter(PLOT == "41",
         Year == 1,
         HARVEST == 1)

highlight_points_3 <- plot_data_years %>% 
  filter(PLOT == "14",
         Year == 1,
         HARVEST == 1)

highlight_points_7 <- plot_data_years %>% 
  filter(PLOT == "3",
         Year == 1,
         HARVEST == 1)

highlight_points_3_high <- plot_data_years %>% 
  filter(PLOT == "47",
         Year == 1,
         HARVEST == 1)

highlight_points_7_high <- plot_data_years %>% 
  filter(PLOT == "42",
         Year == 1,
         HARVEST == 1)

plot_data_years %>% filter(E == 0.64) %>% View()

##### TREAT: LOW #####
gradient_change_plot(data = plot_data_years %>% filter(TREAT == "Low"),
                     facet_var = "Year") +
  labs(
    title = "Predicted Biomass Yield by Species Composition and Evenness (Cutting Frequency: Low)",
    y = expression(bold("Predicted Biomass Yield (t ha"^-1*")")),
    x = "Evenness Level (E)") +
  theme_classic() +
  theme(
    panel.border = element_rect(colour = "black", fill = NA, size = 0.5), 
    strip.background = element_rect(colour = "black", fill = "NA")
  ) +
  theme.ts +
  ylim(2, 6.5) +
  geom_point(
    data = highlight_points,
    aes(x = .Evenness, y = .Pred),
    shape = 1, fill = NA, colour = "red",
    size = 6,      # slightly larger than the pie glyph diameter
    stroke = 1.8   # controls outline thickness
  )

gradient_change_plot(data = plot_data_years %>% filter(TREAT == "Low"),
                     facet_var = "Year") +
  labs(
    title = "Predicted Biomass Yield by Species Composition and Evenness (Cutting Frequency: Low)",
    y = expression(bold("Predicted Biomass Yield (t ha"^-1*")")),
    x = "Evenness") +
  guides(fill = guide_legend(title = "Species")) +
  theme_classic() +
  theme(
    panel.border = element_rect(colour = "black", fill = NA, size = 0.5), 
    strip.background = element_rect(colour = "black", fill = "NA")
  ) +
  theme.ts +
  ylim(2, 6.5) +
  geom_text(
    data = highlight_points,
    aes(x = .Evenness, y = .Pred, label = c("Community 5","Community 8")),
    nudge_x = -0.23, 
    #nudge_y = 0,
    fontface = "bold", 
    size = 3.5, 
    color = "black"
  ) +
  geom_text(
    data = highlight_points_3,
    aes(x = .Evenness, y = .Pred, label = c("Community 3")),
    nudge_x = 0.22, 
    nudge_y = -0.09,
    fontface = "bold", 
    size = 3.5, 
    color = "black") +
  geom_text(
    data = highlight_points_7,
    aes(x = .Evenness, y = .Pred, label = c("Community 7")),
    nudge_x = -0.23, 
    nudge_y = .03,
    fontface = "bold", 
    size = 3.5, 
    color = "black") +
  geom_point(
    data = highlight_points,
    aes(x = .Evenness, y = .Pred),
    shape = 1, fill = NA, colour = "red",
    size = 6,      # slightly larger than the pie glyph diameter
    stroke = 1   # controls outline thickness
  ) +
  geom_point(
    data = highlight_points_3,
    aes(x = .Evenness, y = .Pred),
    shape = 1, fill = NA, colour = "red",
    size = 6,      # slightly larger than the pie glyph diameter
    stroke = 1   # controls outline thickness
  ) +
  geom_point(
    data = highlight_points_7,
    aes(x = .Evenness, y = .Pred),
    shape = 1, fill = NA, colour = "red",
    size = 6,      # slightly larger than the pie glyph diameter
    stroke = 1   # controls outline thickness
  )

##### TREAT: HIGH #####
gradient_change_plot(data = plot_data_years %>% filter(TREAT == "High"),
                     facet_var = "Year") +
  labs(
    title = "Predicted Biomass Yield by Species Composition and Evenness (Cutting Frequency: High)",
    y = expression(bold("Predicted Biomass Yield (t ha"^-1*")")),
    x = "Evenness") +
  guides(fill = guide_legend(title = "Species")) +
  theme_classic() +
  theme(
    panel.border = element_rect(colour = "black", fill = NA, size = 0.5), 
    strip.background = element_rect(colour = "black", fill = "NA")
  ) +
  theme.ts +
  ylim(1.5, 6.5) +
  geom_text(
    data = highlight_points_high,
    aes(x = .Evenness, y = .Pred, label = c("Community 6")),
    nudge_x = -0.24, 
    #nudge_y = 0,
    fontface = "bold", 
    size = 3.5, 
    color = "black") +
  geom_text(
    data = highlight_points_3_high,
    aes(x = .Evenness, y = .Pred, label = c("Community 3")),
    nudge_x = 0.24, 
    #nudge_y = -0.09,
    fontface = "bold", 
    size = 3.5, 
    color = "black") +
  geom_text(
    data = highlight_points_7_high,
    aes(x = .Evenness, y = .Pred, label = c("Community 7")),
    nudge_x = -0.24, 
    #nudge_y = .03,
    fontface = "bold", 
    size = 3.5, 
    color = "black") +
  geom_point(
    data = highlight_points_high,
    aes(x = .Evenness, y = .Pred),
    shape = 1, fill = NA, colour = "red",
    size = 6,      # slightly larger than the pie glyph diameter
    stroke = 1   # controls outline thickness
  ) +
  geom_point(
    data = highlight_points_3_high,
    aes(x = .Evenness, y = .Pred),
    shape = 1, fill = NA, colour = "red",
    size = 6,      # slightly larger than the pie glyph diameter
    stroke = 1   # controls outline thickness
  ) +
  geom_point(
    data = highlight_points_7_high,
    aes(x = .Evenness, y = .Pred),
    shape = 1, fill = NA, colour = "red",
    size = 6,      # slightly larger than the pie glyph diameter
    stroke = 1   # controls outline thickness
  )
##### END: IN USE #####
#######################

# -------------------- NEW DATA PREDICTIONS ----------------------- #

View(new.data)
# gradient prediction plots
new.data.plot_data_years <- gradient_change_data(data = new.data,
                                        prop = c("G1", "G2", "L1", "L2"),
                                        gradient = "richness",
                                        prediction = TRUE,
                                        model = m.DI.UN)

new.data.plot_data_years <- new.data.plot_data_years %>% 
  rename(`Year` = YEARN)

new.data.plot_data_years %>%
  filter(Plot %in% c("81","82","96","97"))
View(new.data.plot_data_years.total)

new.data.plot_data_years.total <- new.data.plot_data_years %>%
  group_by(Plot) %>%
  mutate(.Pred = sum(.Pred)) %>%
  distinct(Plot, .keep_all = T)

##### TREAT: LOW #####
gradient_change_plot(data = new.data.plot_data_years %>% filter(TREAT == "Low"),
                     facet_var = "Year") +
  labs(
    title = "Predicted Biomass Yield by Species Composition and Evenness (Cutting Frequency: Low)",
    y = expression(bold("Predicted Biomass Yield (t ha"^-1*")")),
    x = "Richness") +
  theme_classic() +
  theme(
    panel.border = element_rect(colour = "black", fill = NA, size = 0.5), 
    strip.background = element_rect(colour = "black", fill = "NA")
  ) +
  theme.ts +
  ylim(0, 10)

##### TREAT: HIGH #####
gradient_change_plot(data = new.data.plot_data_years %>% filter(TREAT == "High"),
                     facet_var = "Year") +
  labs(
    title = "Predicted Biomass Yield by Species Composition and Evenness (Cutting Frequency: High)",
    y = expression(bold("Predicted Biomass Yield (t ha"^-1*")")),
    x = "Richness") +
  theme_classic() +
  theme(
    panel.border = element_rect(colour = "black", fill = NA, size = 0.5), 
    strip.background = element_rect(colour = "black", fill = "NA")
  ) +
  theme.ts +
  ylim(0, 10)

# View(new.data.plot_data_years.total)
# iceland.plot.totals %>% filter(PLOT == 14) %>% View()

gradient_change_plot(data = new.data.plot_data_years.total,
                     prop = c("G1","G2","L1","L2"),
                     average = F) +
  facet_grid(~TREAT) +
  labs(
    title = "Predicted Biomass Yield Over Three Years by Species Composition and Richness",
    y = expression(bold("Predicted Biomass Yield (t ha"^-1*")")),
    x = "Richness") +
  guides(fill = guide_legend(title = "Species")) +
  theme_classic() +
  theme(
    panel.border = element_rect(colour = "black", fill = NA, size = 0.5), 
    strip.background = element_rect(colour = "black", fill = "NA")
  ) +
  theme.ts +
  ylim(0, 21)

# -------------------- NEW DATA PREDICTIONS ----------------------- #

gradient_change_plot(data = plot_data_years %>% filter(YEARN == 1),
                     facet_var = "TREAT")

gradient_change_plot(data = plot_data_years %>% filter(YEARN == 2),
                     facet_var = "TREAT")

gradient_change_plot(data = plot_data_years %>% filter(YEARN == 3),
                     facet_var = "TREAT")

# Table of predicted and real means per year by treat
iceland.plot.totals %>%
  dplyr::select(YEARN, TREAT, predicted_yield, HARV_YIELD_YEAR_TOTAL) %>%
  dplyr::group_by(YEARN, TREAT) %>%
  dplyr::summarise(ybarhat = mean(predicted_yield),
                   ybar = mean(HARV_YIELD_YEAR_TOTAL)) %>%
  dplyr::mutate(diff.perc = ((ybarhat-ybar)/ybar)*100)

# ----------------------------------------------------------------------------------------------------
# ------------------------------------------ Theta ---------------------------------------------------
# ----------------------------------------------------------------------------------------------------

install.packages("DImodelsMulti")
library(DImodelsMulti)

m.full.year1.theta <- DI(y = "HARV_YIELD_YEAR_TOTAL", 
              prop = c("G1", "G2", "L1", "L2"), 
              #treat = "DENS", 
              DImodel = "FULL", 
              extra_formula = ~ TREAT:(G1 + G2 + L1 + L2 + G1:G2 + G1:L1 + G1:L2 + G2:L1 + G2:L2 + L1:L2 + DENS),
              estimate_theta = TRUE,
              data = iceland.year1.plot.totals)
summary(m.full.year1.theta)
m.full.year1.theta$coefficients['theta'] # <-- 0.27

m.full.year1 <- DI(y = "HARV_YIELD_YEAR_TOTAL", 
              prop = c("G1", "G2", "L1", "L2"), 
              #treat = "DENS", 
              DImodel = "FULL", 
              extra_formula = ~ TREAT:(G1 + G2 + L1 + L2 + G1:G2 + G1:L1 + G1:L2 + G2:L1 + G2:L2 + L1:L2 + DENS),
              estimate_theta = FALSE,
              theta = 1,
              data = iceland.year1.plot.totals)
summary(m.full.year1)

#### #### #### #### #### #### #### #### #### #### 
#### testing building a contributions table #####
#### #### #### #### #### #### #### #### #### #### 

prep_iceland.year1.plot.totals.low <- iceland.year1.plot.totals %>%
  mutate(bar_labs = case_when(G1 == 1.00 ~ "G1_mono",
                              G2 == 1.00 ~ "G2_mono",
                              L1 == 1.00 ~ "L1_mono",
                              L2 == 1.00 ~ "L2_mono",
                              G1 == 0.70 ~ "G1_dom",
                              G2 == 0.70 ~ "G2_dom",
                              L1 == 0.70 ~ "L1_dom",
                              L2 == 0.70 ~ "L2_dom",
                              G1 == 0.40 & G2 == 0.40 ~ "G1-G2",
                              G1 == 0.40 & L1 == 0.40 ~ "G1-L1",
                              G1 == 0.40 & L2 == 0.40 ~ "G1-L2",
                              G2 == 0.40 & L1 == 0.40 ~ "G2-L1",
                              G2 == 0.40 & L2 == 0.40 ~ "G2-L2",
                              L1 == 0.40 & L2 == 0.40 ~ "L1-L2",
                              .default = "Cent")) %>%
  filter(DENS == "High",
         TREAT == "Low")
#View(prep_iceland.year1.plot.totals.low)

prep_iceland.year2.plot.totals.low <- iceland.year2.plot.totals %>%
  mutate(bar_labs = case_when(G1 == 1.00 ~ "G1_mono",
                              G2 == 1.00 ~ "G2_mono",
                              L1 == 1.00 ~ "L1_mono",
                              L2 == 1.00 ~ "L2_mono",
                              G1 == 0.70 ~ "G1_dom",
                              G2 == 0.70 ~ "G2_dom",
                              L1 == 0.70 ~ "L1_dom",
                              L2 == 0.70 ~ "L2_dom",
                              G1 == 0.40 & G2 == 0.40 ~ "G1-G2",
                              G1 == 0.40 & L1 == 0.40 ~ "G1-L1",
                              G1 == 0.40 & L2 == 0.40 ~ "G1-L2",
                              G2 == 0.40 & L1 == 0.40 ~ "G2-L1",
                              G2 == 0.40 & L2 == 0.40 ~ "G2-L2",
                              L1 == 0.40 & L2 == 0.40 ~ "L1-L2",
                              .default = "Cent")) %>%
  filter(DENS == "High",
         TREAT == "Low")

prep_iceland.year3.plot.totals.low <- iceland.year3.plot.totals %>%
  mutate(bar_labs = case_when(G1 == 1.00 ~ "G1_mono",
                              G2 == 1.00 ~ "G2_mono",
                              L1 == 1.00 ~ "L1_mono",
                              L2 == 1.00 ~ "L2_mono",
                              G1 == 0.70 ~ "G1_dom",
                              G2 == 0.70 ~ "G2_dom",
                              L1 == 0.70 ~ "L1_dom",
                              L2 == 0.70 ~ "L2_dom",
                              G1 == 0.40 & G2 == 0.40 ~ "G1-G2",
                              G1 == 0.40 & L1 == 0.40 ~ "G1-L1",
                              G1 == 0.40 & L2 == 0.40 ~ "G1-L2",
                              G2 == 0.40 & L1 == 0.40 ~ "G2-L1",
                              G2 == 0.40 & L2 == 0.40 ~ "G2-L2",
                              L1 == 0.40 & L2 == 0.40 ~ "L1-L2",
                              .default = "Cent")) %>%
  filter(DENS == "High",
         TREAT == "Low")

prediction_contributions_data.yr1 <- prediction_contributions_data(data = prep_iceland.year1.plot.totals.low,
                              model = m.DI.FULL,
                              #interval = "confidence",
                              bar_labs = "bar_labs")
#View(prediction_contributions_data)

prep_iceland.plot.totals.low <- iceland.plot.totals %>%
  mutate(bar_labs = case_when(G1 == 1.00 ~ "G1 mono",
                              G2 == 1.00 ~ "G2 mono",
                              L1 == 1.00 ~ "L1 mono",
                              L2 == 1.00 ~ "L2 mono",
                              G1 == 0.70 ~ "G1 dom",
                              G2 == 0.70 ~ "G2 dom",
                              L1 == 0.70 ~ "L1 dom",
                              L2 == 0.70 ~ "L2 dom",
                              G1 == 0.40 & G2 == 0.40 ~ "G1-G2",
                              G1 == 0.40 & L1 == 0.40 ~ "G1-L1",
                              G1 == 0.40 & L2 == 0.40 ~ "G1-L2",
                              G2 == 0.40 & L1 == 0.40 ~ "G2-L1",
                              G2 == 0.40 & L2 == 0.40 ~ "G2-L2",
                              L1 == 0.40 & L2 == 0.40 ~ "L1-L2",
                              .default = "Cent"))

prediction_contributions_data <- prediction_contributions_data(data = prep_iceland.plot.totals.low,
                                                                   model = m.DI.UN,
                                                                   bar_labs = "bar_labs")
#View(prediction_contributions_data)

# prediction_contributions_data <- rbind(prediction_contributions_data.yr1,
#                                        prediction_contributions_data.yr2,
#                                        prediction_contributions_data.yr3)

prediction_contributions_data <- prediction_contributions_data %>%
  mutate(effect_type = case_when(.Contributions %in% c("YEARN1:TREATLow:G1",
                                                       "YEARN1:TREATLow:G2",
                                                       "YEARN1:TREATLow:L1",
                                                       "YEARN1:TREATLow:L2",
                                                       "YEARN2:TREATLow:G1",
                                                       "YEARN2:TREATLow:G2",
                                                       "YEARN2:TREATLow:L1",
                                                       "YEARN2:TREATLow:L2",
                                                       "YEARN3:TREATLow:G1",
                                                       "YEARN3:TREATLow:G2",
                                                       "YEARN3:TREATLow:L1",
                                                       "YEARN3:TREATLow:L2",
                                                       "YEARN1:TREATHigh:G1",
                                                       "YEARN1:TREATHigh:G2",
                                                       "YEARN1:TREATHigh:L1",
                                                       "YEARN1:TREATHigh:L2",
                                                       "YEARN2:TREATHigh:G1",
                                                       "YEARN2:TREATHigh:G2",
                                                       "YEARN2:TREATHigh:L1",
                                                       "YEARN2:TREATHigh:L2",
                                                       "YEARN3:TREATHigh:G1",
                                                       "YEARN3:TREATHigh:G2",
                                                       "YEARN3:TREATHigh:L1",
                                                       "YEARN3:TREATHigh:L2") ~ "Identity effects",
                                 .default = "Interaction effects"))

#View(prediction_contributions_data)
#View(prediction_contributions_data_simple.all)

prediction_contributions_data_simple.all <- prediction_contributions_data %>%
  filter(HARVEST == 1) %>%
  group_by(PLOT, effect_type) %>%
  mutate(effect = sum(.Value)) %>%
  distinct(PLOT, YEARN, effect_type, .keep_all = TRUE)

prediction_contributions_data_simple.yr1 <- prediction_contributions_data %>%
  filter(YEARN == 1, HARVEST == 1) %>%
  group_by(PLOT, effect_type) %>%
  mutate(effect = sum(.Value)) %>%
  distinct(PLOT, effect_type, .keep_all = TRUE)

#View(prediction_contributions_data_simple.yr1)

prediction_contributions_data_simple.yr2 <- prediction_contributions_data %>%
  filter(YEARN == 2, HARVEST == 1) %>%
  group_by(PLOT, effect_type) %>%
  mutate(effect = sum(.Value)) %>%
  distinct(PLOT, effect_type, .keep_all = TRUE)

prediction_contributions_data_simple.yr3 <- prediction_contributions_data %>%
  filter(YEARN == 3, HARVEST == 1) %>%
  group_by(PLOT, effect_type) %>%
  mutate(effect = sum(.Value)) %>%
  distinct(PLOT, effect_type, .keep_all = TRUE)

prediction_contributions_data_simple <- rbind(prediction_contributions_data_simple.yr1,
                                              prediction_contributions_data_simple.yr2,
                                              prediction_contributions_data_simple.yr3)

#View(prediction_contributions_data_simple)
#write.csv(prediction_contributions_data_simple, file = "prediction_contributions_data_simple.csv")

# prediction_contributions_plot(data = prediction_contributions_data) +
#   facet_grid(~TREAT, scale = "free_x", space = "free_x",
#              labeller = label_both) +
#   theme(
#     axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1)
#     )
# 
# prediction_contributions_plot(data = prediction_contributions_data_simple,
#                               se = TRUE) +
#   facet_grid(~TREAT, scale = "free_x", space = "free_x",
#              labeller = label_both) +
#   theme(
#     axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1)
#   )
# 
# ggplot(data = prediction_contributions_data_simple, aes(x = bar_labs, y = effect, fill = effect_type)) +
#   geom_bar(stat = "identity") +
#   facet_grid(~TREAT, scale = "free_x", space = "free_x",
#              labeller = label_both) +
#   theme(
#     axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1)
#   )
    
anova(m.full.year1, m.full.year1.theta, test = "LRT") #theta is not significantly different from 1 (likelihood ratio test)
-2 * (logLik(m.full.year1) - logLik(m.full.year1.theta)) #2.81
pchisq(2.81, df = 1, lower.tail = FALSE) #0.09367838
AICc(m.full.year1, m.full.year1.theta) #theta has higher AICc

m.full.year2.theta <- DI(y = "HARV_YIELD_YEAR_TOTAL", 
                         prop = c("G1", "G2", "L1", "L2"), 
                         #treat = "DENS", 
                         DImodel = "FULL", 
                         extra_formula = ~ TREAT:(G1 + G2 + L1 + L2 + G1:G2 + G1:L1 + G1:L2 + G2:L1 + G2:L2 + L1:L2 + DENS),
                         estimate_theta = TRUE,
                         data = iceland.year2.plot.totals)
summary(m.full.year2.theta)
m.full.year2.theta$coefficients['theta'] # <-- 0.78

m.full.year2 <- DI(y = "HARV_YIELD_YEAR_TOTAL", 
                   prop = c("G1", "G2", "L1", "L2"), 
                   #treat = "DENS", 
                   DImodel = "FULL", 
                   extra_formula = ~ TREAT:(G1 + G2 + L1 + L2 + G1:G2 + G1:L1 + G1:L2 + G2:L1 + G2:L2 + L1:L2 + DENS),
                   estimate_theta = FALSE,
                   theta = 1,
                   data = iceland.year2.plot.totals)
summary(m.full.year2)

anova(m.full.year2, m.full.year2.theta, test = "LRT") #theta is not significantly different from 1 (likelihood ratio test)
-2 * (logLik(m.full.year2) - logLik(m.full.year2.theta)) #0.950832
pchisq(0.950832, df = 1, lower.tail = FALSE) #0.3295076
AICc(m.full.year2, m.full.year2.theta) #theta has higher AICc


m.full.year3.theta <- DI(y = "HARV_YIELD_YEAR_TOTAL", 
                         prop = c("G1", "G2", "L1", "L2"), 
                         #treat = "DENS", 
                         DImodel = "FULL", 
                         extra_formula = ~ TREAT:(G1 + G2 + L1 + L2 + G1:G2 + G1:L1 + G1:L2 + G2:L1 + G2:L2 + L1:L2 + DENS),
                         estimate_theta = TRUE,
                         data = iceland.year3.plot.totals)
summary(m.full.year3.theta)
m.full.year3.theta$coefficients['theta'] # <-- 0.81
-2 * (logLik(m.full.year3) - logLik(m.full.year3.theta)) #0.7413323
pchisq(0.7413323, df = 1, lower.tail = FALSE) #0.3892344
AICc(m.full.year3, m.full.year3.theta) #theta has higher AICc

m.full.year3 <- DI(y = "HARV_YIELD_YEAR_TOTAL", 
                   prop = c("G1", "G2", "L1", "L2"), 
                   #treat = "DENS", 
                   DImodel = "FULL", 
                   extra_formula = ~ TREAT:(G1 + G2 + L1 + L2 + G1:G2 + G1:L1 + G1:L2 + G2:L1 + G2:L2 + L1:L2 + DENS),
                   estimate_theta = FALSE,
                   theta = 1,
                   data = iceland.year3.plot.totals)
summary(m.full.year3)
anova(m.full.year3, m.full.year3.theta, test = "LRT") #theta is not significantly different from 1 (likelihood ratio test)

# ----------------------------------------------------------------------------------------------------
# ---------------------------------------- Ternary Diagrams ------------------------------------------
# ----------------------------------------------------------------------------------------------------

# models:
# - m.full.year1
# - m.full.year2
# - m.full.year3

### - m.full.year1 ###
conditional_ternary(m.full.year1, tern_vars = c("G2", "L1", "L2"),
                    conditional = data.frame("G1" = c(0, 0.25, 0.5)),
                    add_var = list("TREAT" = factor("High", levels = c("Low", "High"))),
                    lower_lim = 0, upper_lim = 10, nlevels  = 15) +
  labs(
    title = "Predicted Biomass Yield by Species Composition & Relative Abundance",
    subtitle = "Cutting Frequency: High",
    fill = expression(bold("Predicted Biomass Yield (t ha"^-1*")")))  +
  theme(
    title = element_text(angle = 0, color='black', face='bold', size = 12),
    plot.subtitle = element_text(size = 12, face = 'bold', margin = margin(b = 5, t = 5)),
    legend.title = element_text(face='bold', size = 12)
  )
#theme.ts

conditional_ternary(m.full.year1, tern_vars = c("G2", "L1", "L2"),
                    conditional = data.frame("G1" = c(0, 0.25, 0.5)),
                    add_var = list("TREAT" = factor("Low", levels = c("Low", "High"))),
                    lower_lim = 0, upper_lim = 10, nlevels  = 15) +
  labs(
    title = "Predicted Biomass Yield by Species Composition & Relative Abundance",
    subtitle = "Cutting Frequency: Low",
    fill = expression(bold("Predicted Biomass Yield (t ha"^-1*")")))  +
  theme(
    title = element_text(angle = 0, color='black', face='bold', size = 12),
    plot.subtitle = element_text(size = 12, face = 'bold', margin = margin(b = 5, t = 5)),
    legend.title = element_text(face='bold', size = 12)
  )

### - m.full.year2 ###
conditional_ternary(m.full.year2, tern_vars = c("G2", "L1", "L2"),
                    conditional = data.frame("G1" = c(0, 0.25, 0.5)),
                    add_var = list("TREAT" = factor("High", levels = c("Low", "High"))),
                    lower_lim = 0, upper_lim = 10, nlevels  = 15) +
  labs(
    title = "Predicted Biomass Yield by Species Composition & Relative Abundance",
    fill = "Predicted\nYield")  +
  theme(
    title = element_text(angle = 0, color='black', face='bold', size = 10)
  )
#theme.ts

conditional_ternary(m.full.year2, tern_vars = c("G2", "L1", "L2"),
                    conditional = data.frame("G1" = c(0, 0.25, 0.5)),
                    add_var = list("TREAT" = factor("Low", levels = c("Low", "High"))),
                    lower_lim = 0, upper_lim = 10, nlevels  = 15) +
  labs(
    title = "Predicted Biomass Yield by Species Composition & Relative Abundance") +
  theme(
    title = element_text(angle = 0, color='black', face='bold', size = 10)
  )

### - m.full.year3 ###
conditional_ternary(m.full.year3, tern_vars = c("G2", "L1", "L2"),
                    conditional = data.frame("G1" = c(0, 0.25, 0.5)),
                    add_var = list("TREAT" = factor("High", levels = c("Low", "High"))),
                    lower_lim = 0, upper_lim = 10, nlevels  = 15) +
  labs(
    title = "Predicted Biomass Yield by Species Composition & Relative Abundance") + 
  theme(
    title = element_text(angle = 0, color='black', face='bold', size = 10)
  )
#theme.ts

conditional_ternary(m.full.year3, tern_vars = c("G2", "L1", "L2"),
                    conditional = data.frame("G1" = c(0, 0.25, 0.5)),
                    add_var = list("TREAT" = factor("Low", levels = c("Low", "High"))),
                    lower_lim = 0, upper_lim = 10, nlevels  = 15) +
  labs(
    title = "Predicted Biomass Yield by Species Composition & Relative Abundance") +
  theme(
    title = element_text(angle = 0, color='black', face='bold', size = 10)
  )

# ----------------------------------------------------------------------------------------------------
# --------------------------------------- Linear Hypotheses ------------------------------------------
# ----------------------------------------------------------------------------------------------------

library(car)

# Test YEARN1 linearHypotheses
linearHypothesis(m.DI.UN, "YEARN1:TREATLow:G1 - YEARN1:TREATHigh:G1 = 0") #p-value = 0.001199 *
linearHypothesis(m.DI.UN, "YEARN1:TREATLow:G2 - YEARN1:TREATHigh:G2 = 0") #p-value = 0.09889
linearHypothesis(m.DI.UN, "YEARN1:TREATLow:L1 - YEARN1:TREATHigh:L1 = 0") #p-value = 2.803e-06 *
linearHypothesis(m.DI.UN, "YEARN1:TREATLow:L2 - YEARN1:TREATHigh:L2 = 0") #p-value = 0.6675
linearHypothesis(m.DI.UN, "YEARN1:TREATLow:G1:L2 - YEARN1:TREATHigh:G1:L2 = 0") #p-value = 0.2206

# Repeat for YEARN2
linearHypothesis(m.DI.UN, "YEARN2:TREATLow:G1 - YEARN2:TREATHigh:G1 = 0") #p-value = 8.514e-08 *
linearHypothesis(m.DI.UN, "YEARN2:TREATLow:G2 - YEARN2:TREATHigh:G2 = 0") #p-value = 0.0007946 *
linearHypothesis(m.DI.UN, "YEARN2:TREATLow:L1 - YEARN2:TREATHigh:L1 = 0") #p-value = 7.69e-05 *
linearHypothesis(m.DI.UN, "YEARN2:TREATLow:L2 - YEARN2:TREATHigh:L2 = 0") #p-value = 0.01498 *

# Repeat for YEARN2
linearHypothesis(m.DI.UN, "YEARN3:TREATLow:G1 - YEARN3:TREATHigh:G1 = 0") #p-value = 0.0003706 *
linearHypothesis(m.DI.UN, "YEARN3:TREATLow:G2 - YEARN3:TREATHigh:G2 = 0") #p-value = 0.5568
linearHypothesis(m.DI.UN, "YEARN3:TREATLow:L1 - YEARN3:TREATHigh:L1 = 0") #p-value = 0.002061 *
linearHypothesis(m.DI.UN, "YEARN3:TREATLow:L2 - YEARN3:TREATHigh:L2 = 0") #p-value = 0.7121

# Test cross-year linearHypotheses (G1) (TREATLow)
linearHypothesis(m.DI.UN, "YEARN1:TREATLow:G1 - YEARN2:TREATLow:G1 = 0") #p-value = 4.22e-12 *
linearHypothesis(m.DI.UN, "YEARN2:TREATLow:G1 - YEARN3:TREATLow:G1 = 0") #p-value = 3.229e-06 *

# Test cross-year linearHypotheses (G2)  (TREATLow)
linearHypothesis(m.DI.UN, "YEARN1:TREATLow:G2 - YEARN2:TREATLow:G2 = 0") #p-value = 0.04854 *
linearHypothesis(m.DI.UN, "YEARN2:TREATLow:G2 - YEARN3:TREATLow:G2 = 0") #p-value = 1.993e-10 *

# Test cross-year linearHypotheses (L1)  (TREATLow)
linearHypothesis(m.DI.UN, "YEARN1:TREATLow:L1 - YEARN2:TREATLow:L1 = 0") #p-value = 5.917e-13 *
linearHypothesis(m.DI.UN, "YEARN2:TREATLow:L1 - YEARN3:TREATLow:L1 = 0") #p-value = 0.5612

# Test cross-year linearHypotheses (L2)  (TREATLow)
linearHypothesis(m.DI.UN, "YEARN1:TREATLow:L2 - YEARN2:TREATLow:L2 = 0") #p-value = 0.9192
linearHypothesis(m.DI.UN, "YEARN2:TREATLow:L2 - YEARN3:TREATLow:L2 = 0") #p-value = 0.2618

# Test cross-year linearHypotheses (G1) (TREATHigh)
linearHypothesis(m.DI.UN, "YEARN1:TREATHigh:G1 - YEARN2:TREATHigh:G1 = 0") #p-value = 2.618e-15 *
linearHypothesis(m.DI.UN, "YEARN2:TREATHigh:G1 - YEARN3:TREATHigh:G1 = 0") #p-value = 0.7451

# Test cross-year linearHypotheses (G2) (TREATHigh)
linearHypothesis(m.DI.UN, "YEARN1:TREATHigh:G2 - YEARN2:TREATHigh:G2 = 0") #p-value = 0.002309 *
linearHypothesis(m.DI.UN, "YEARN2:TREATHigh:G2 - YEARN3:TREATHigh:G2 = 0") #p-value = 0.6188

# Test cross-year linearHypotheses (L1) (TREATHigh)
linearHypothesis(m.DI.UN, "YEARN1:TREATHigh:L1 - YEARN2:TREATHigh:L1 = 0") #p-value = 0.00145 *
linearHypothesis(m.DI.UN, "YEARN2:TREATHigh:L1 - YEARN3:TREATHigh:L1 = 0") #p-value = 0.02067 * (positive)

# Test cross-year linearHypotheses (L2) (TREATHigh)
linearHypothesis(m.DI.UN, "YEARN1:TREATHigh:L2 - YEARN2:TREATHigh:L2 = 0") #p-value = 0.03308 *
linearHypothesis(m.DI.UN, "YEARN2:TREATHigh:L2 - YEARN3:TREATHigh:L2 = 0") #p-value = 1.63e-05 * (positive)

# Test cross-year linearHypotheses (G1:L1) (TREATHigh)
linearHypothesis(m.DI.UN, "YEARN1:TREATHigh:G1:L1 - YEARN2:TREATHigh:G1:L1 = 0") #p-value = 0.7605
linearHypothesis(m.DI.UN, "YEARN2:TREATHigh:G1:L1 - YEARN3:TREATHigh:G1:L1 = 0") #p-value = 0.0642

# Test cross-year linearHypotheses (G1:L2) (TREATLow)
linearHypothesis(m.DI.UN, "YEARN1:TREATLow:G1:L2 - YEARN2:TREATLow:G1:L2 = 0") #p-value = 0.4058
linearHypothesis(m.DI.UN, "YEARN2:TREATLow:G1:L2 - YEARN3:TREATLow:G1:L2 = 0") #p-value = 0.4468


# ----------------------------------------------------------------------------------------------------
# ----------------------------------------- SCRACTH --------------------------------------------------
# ----------------------------------------------------------------------------------------------------

m.DIfunction <- DI(y = "HARV_YIELD_YEAR_TOTAL", 
              prop = c("G1", "G2", "L1", "L2"), 
              #treat = "DENS", 
              DImodel = "FG", 
              FG = c("G","G","L","L"),
              extra_formula = ~ TREAT:DENS + TREAT:FG  + TREAT:G1 + TREAT:G2 + TREAT:L1 + TREAT:L2,
              theta = 1,
              data = iceland.year1.plot.totals)
summary(m.DIfunction)

m.DIfunction2 <- DI(y = "HARV_YIELD_YEAR_TOTAL",
                    prop = c("G1", "G2", "L1", "L2"), 
                    custom_formula = HARV_YIELD_YEAR_TOTAL ~  0 
                    + TREAT:(G1 + G2 + L1 + L2 
                    + G1:G2 + G1:L1 + G1:L2 + G2:L1 + G2:L2 + L1:L2 + DENS),
                   data = iceland.year1.plot.totals)
summary(m.DIfunction2)

df <- iceland.plot.totals %>%
  dplyr::select(-E)

df <- df %>%
  group_by(PLOT, YEARN)
  
df.yearly <- df %>%
  dplyr::group_by(PLOT, YEARN, TREAT, DENS, G1, G2, L1, L2) %>%
  dplyr::summarise(YIELD = sum(HARV_YIELD)) %>%
  dplyr::ungroup()

m.DI.multi <- DImulti(y = "YIELD",
        prop = c("G1", "G2", "L1", "L2"),
        time = c("YEARN", "un"),
        estimate_theta = FALSE,
        theta = 1,
        unit_IDs = "PLOT",
        DImodel = "FULL",
        FG = c("G","G","L","L"),
        #extra_fixed = ~ 1:TREAT,
        method = "REML",
        data = df.yearly)
summary(m.DI.multi)

m.DI.multi.TREAT <- DImulti(y = "YIELD",
                      prop = c("G1", "G2", "L1", "L2"),
                      time = c("YEARN", "un"),
                      estimate_theta = FALSE,
                      theta = 1,
                      unit_IDs = "PLOT",
                      DImodel = "FULL",
                      #FG = c("G","G","L","L"),
                      extra_fixed = ~ YEARN:TREAT:(G1 + G2 + L1 + L2 + G1:G2 + G1:L1 + G1:L2 + G2:L1 + DENS),
                      method = "REML",
                      data = df.yearly)
summary(m.DI.multi.TREAT)

full <- DI_data(prop = c("G1", "G2", "L1", "L2"),
        data = iceland.year1.plot.totals,
        theta = 1, 
        what = c("FULL"))

autoDI(y="HARV_YIELD_YEAR_TOTAL", 
       prop=c("G1", "G2", "L1", "L2"), 
       treat = "TREAT", 
       FG = c("G", "G", "L", "L"), 
       data = iceland.year1.plot.totals, 
       selection= "Ftest") # don't use this because it adds the treatment as an additive variable instead of crossing it with other covariates
