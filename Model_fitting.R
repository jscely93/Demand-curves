#load packages
library(beezdemand)
library(knitr)
library(tidyverse)
library(dplyr)
library(ggpubr)
library(gtools)
library(psych)
library(effsize)
library(car)

#Creating groups and comparing alpha with hs
library(readr)
gasto_personal <- read_delim("data_personal_id_p_c.csv", 
                             delim = ";", escape_double = FALSE, trim_ws = TRUE)

dat_per <- gasto_personal
library(readr)
gasto_prosocial <- read_delim("data_prosocial_id_p_c.csv", 
                              delim = ";", escape_double = FALSE, trim_ws = TRUE)

dat_pro <- gasto_prosocial
dat_per$group <- c(rep("a", 72))
dat_pro$group <- c(rep("b", 76))
new_data <- rbind(dat_per, dat_pro)
long_data <- tidyr::gather(new_data, price, consumption, -id, -group)
long_data$consumption[long_data$consumption == 0] <- 0.001
long_data <- arrange(long_data, id)
colnames(long_data) <- c("id", "group", "x", "y")
long_data$x <- as.numeric(long_data$x)
long_data$y <- as.numeric(long_data$y)
GetDescriptives(dat = long_data, bwplot = TRUE, outdir = "~/JSCA 2/Noveno semestre/Tesis/Analisis Tesis",
                device = "png", filename = "descrip_long_data")
ChangeData(dat = long_data, nrepl = "all", replnum = 0.001,
           rem0 = FALSE, remq0e = FALSE, replfree = NULL)
CheckUnsystematic(dat = long_data, deltaq = 0.025, bounce = 0.1, reversals = 0,
                  ncons0 = 2)
GetEmpirical(dat = long_data)
FitCurves(dat = long_data, equation = "hs")
ef <- ExtraF(dat = long_data, equation = "hs", xcol = "x", ycol = "y",
             groupcol = "group", verbose = TRUE)
ef$dfres

#Plotting
ggplot(long_data, aes(x = x, y = y, group = group)) +
  geom_line(aes(x = x, y = y, group = group, color = group), 
            data = ef$newdat[ef$newdat$x >= .1, ]) +
  stat_summary(fun.data = mean_se, aes(width = .05, color = group), 
               geom = "errorbar") +
  stat_summary(fun.y = mean, aes(fill = group), geom = "point", shape = 21, 
               color = "black", stroke = .75, size = 4) +
  scale_x_log10(limits = c(.4, 50), breaks = c(.1, 1, 10, 100)) +
  scale_color_discrete(name = "Group") +
  scale_fill_discrete(name = "Group") +
  labs(x = "Price per Drink", y = "Drinks Purchased") +
  theme(legend.position = c(.85, .75)) +
  theme_apa()

#Creating groups and comparing Q0 with hs
library(readr)
gasto_personal <- read_delim("data_personal_id_p_c.csv", 
                             delim = ";", escape_double = FALSE, trim_ws = TRUE)

dat_per <- gasto_personal
library(readr)
gasto_prosocial <- read_delim("data_prosocial_id_p_c.csv", 
                              delim = ";", escape_double = FALSE, trim_ws = TRUE)

dat_pro <- gasto_prosocial
dat_per$group <- c(rep("a", 72))
dat_pro$group <- c(rep("b", 76))
new_data <- rbind(dat_per, dat_pro)
long_data <- tidyr::gather(new_data, price, consumption, -id, -group)
long_data$consumption[long_data$consumption == 0] <- 0.001
long_data <- arrange(long_data, id)
colnames(long_data) <- c("id", "group", "x", "y")
long_data$x <- as.numeric(long_data$x)
long_data$y <- as.numeric(long_data$y)
GetDescriptives(dat = long_data, bwplot = TRUE, outdir = "~/JSCA 2/Noveno semestre/Tesis/Analisis Tesis",
                device = "png", filename = "descrip_long_data")
ChangeData(dat = long_data, nrepl = "all", replnum = 0.001,
           rem0 = FALSE, remq0e = FALSE, replfree = NULL)
CheckUnsystematic(dat = long_data, deltaq = 0.025, bounce = 0.1, reversals = 0,
                  ncons0 = 2)
GetEmpirical(dat = long_data)
FitCurves(dat = long_data, equation = "hs")
ef <- ExtraF(dat = long_data, equation = "hs", xcol = "x", ycol = "y",
             groupcol = "group", compare = Q0, verbose = TRUE)
ef$dfres

#Creating groups and comparing alpha with koff
library(readr)
gasto_personal <- read_delim("data_personal_id_p_c.csv", 
                             delim = ";", escape_double = FALSE, trim_ws = TRUE)

dat_per <- gasto_personal
library(readr)
gasto_prosocial <- read_delim("data_prosocial_id_p_c.csv", 
                              delim = ";", escape_double = FALSE, trim_ws = TRUE)

dat_pro <- gasto_prosocial
dat_per$group <- c(rep("a", 72))
dat_pro$group <- c(rep("b", 76))
new_data <- rbind(dat_per, dat_pro)
long_data <- tidyr::gather(new_data, price, consumption, -id, -group)
long_data <- arrange(long_data, id)
colnames(long_data) <- c("id", "group", "x", "y")
long_data$x <- as.numeric(long_data$x)
long_data$y <- as.numeric(long_data$y)
FitCurves(dat = long_data, equation = "koff")
ef <- ExtraF(dat = long_data, equation = "koff",
             groupcol = "group", verbose = TRUE)
ef$dfres

#Plotting
ggplot(long_data, aes(x = x, y = y, group = group)) +
  geom_line(aes(x = x, y = y, group = group, color = group), 
            data = ef$newdat[ef$newdat$x >= .1, ]) +
  stat_summary(fun.data = mean_se, aes(width = .05, color = group), 
               geom = "errorbar") +
  stat_summary(fun.y = mean, aes(fill = group), geom = "point", shape = 21, 
               color = "black", stroke = .75, size = 4) +
  scale_x_log10(limits = c(.4, 50), breaks = c(.1, 1, 10, 100)) +
  scale_color_discrete(name = "Group") +
  scale_fill_discrete(name = "Group") +
  labs(x = "Price per Toilet paper", y = "Toilet paper Purchased") +
  theme(legend.position = c(.85, .75)) +
  theme_apa()