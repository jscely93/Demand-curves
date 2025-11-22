#load packages
library(beezdemand)
library(knitr)
library(tidyverse)
library(dplyr)
library(ggpubr)
library(gtools)
library(ggplot2)
library(rstatix)

# Chi-square analysis for groups and gender

library(readr)
data_filtro_2_personal <- read_delim("data_filtro_2_personal.csv", 
                                     delim = ";", escape_double = FALSE, trim_ws = TRUE)

library(readr)
data_filtro_2_prosocial <- read_delim("data_filtro_2_prosocial.csv", 
                                      delim = ";", escape_double = FALSE, trim_ws = TRUE)

per_gender <- data_filtro_2_personal$`sexo:1`
per_gender <- as.data.frame(per_gender)
colnames(per_gender) <- "gender"
per_gender$gender_name <- ifelse(per_gender$gender=="1", "male", ifelse(per_gender$gender=="2", "female", 0))

pro_gender <- data_filtro_2_prosocial$`sexo:1`
pro_gender <- as.data.frame(pro_gender)
colnames(pro_gender) <- "gender"
pro_gender$gender_name <- ifelse(pro_gender$gender=="1", "male", ifelse(pro_gender$gender=="2", "female", 0))

per_gender$group <- c(rep("personal", 72))
pro_gender$group <- c(rep("prosocial", 76))

per_gender <- per_gender[,-1]
pro_gender <- pro_gender[,-1]
full_gender_data <- rbind(per_gender, pro_gender)
colnames(full_gender_data) <- c("gender", "group")

table(full_gender_data$gender, full_gender_data$group)

length(which(per_gender$gender_name == "female"))
length(which(per_gender$gender_name == "male"))
length(which(pro_gender$gender_name == "female"))
length(which(pro_gender$gender_name == "male"))

ggplot(full_gender_data) +
  aes(x = group, fill = gender) +
  geom_bar(position = "dodge")

chi_square_test <- chisq.test(table(full_gender_data$gender, full_gender_data$group))
chi_square_test

# Kruskal-Wallis analysis for group differences in age

library(readr)
data_filtro_2_personal <- read_delim("data_filtro_2_personal.csv", 
                                     delim = ";", escape_double = FALSE, trim_ws = TRUE)

library(readr)
data_filtro_2_prosocial <- read_delim("data_filtro_2_prosocial.csv", 
                                      delim = ";", escape_double = FALSE, trim_ws = TRUE)

per_age <- data_filtro_2_personal$`edad:1`
mean(per_age)
var(per_age)

pro_age <- data_filtro_2_prosocial$`edad:1`
mean(pro_age)
var(pro_age)

ggdensity(per_age, 
          main = "Density plot of personal age",
          xlab = "age")
shapiro.test(per_age)

ggdensity(pro_age, 
          main = "Density plot of personal age",
          xlab = "age")
shapiro.test(pro_age)

wilcox_test <- wilcox.test(per_age, pro_age)

per_age <- as.data.frame(per_age)
pro_age <- as.data.frame(pro_age)
group_per <- c(rep(0, 72))
group_pro <- c(rep(1, 76))
df_per_age <- cbind(per_age, group_per)
colnames(df_per_age) <- c("age", "group")
df_pro_age <- cbind(pro_age, group_pro)
colnames(df_pro_age) <- c("age", "group")
all_ages <- rbind(df_per_age, df_pro_age)
all_ages$group <- as.factor(all_ages$group)
wilcox_test(data = all_ages, formula = age ~ group)
all_ages %>% wilcox_effsize(age ~ group)
kruskal.test(age ~ group, data = all_ages)

# Chi-square analysis for groups and education

library(readr)
data_filtro_2_personal <- read_delim("data_filtro_2_personal.csv", 
                                     delim = ";", escape_double = FALSE, trim_ws = TRUE)

library(readr)
data_filtro_2_prosocial <- read_delim("data_filtro_2_prosocial.csv", 
                                      delim = ";", escape_double = FALSE, trim_ws = TRUE)

per_edu <- data_filtro_2_personal$`NivelEducativo:1`
per_edu <- as.data.frame(per_edu)
colnames(per_edu) <- "education"

pro_edu <- data_filtro_2_prosocial$`NivelEducativo:1`
pro_edu <- as.data.frame(pro_edu)
colnames(pro_edu) <- "education"

per_edu$group <- c(rep("personal", 72))
pro_edu$group <- c(rep("prosocial", 76))

full_edu_data <- rbind(per_edu, pro_edu)
colnames(full_edu_data) <- c("education", "group")

table(full_edu_data$education, full_edu_data$group)

length(which(per_edu$education == 4))
length(which(pro_edu$education == 4))

ggplot(full_edu_data) +
  aes(x = group, fill = education) +
  geom_bar(position = "fill")

fisher_test <- fisher.test(table(full_edu_data$education, full_edu_data$group))
fisher_test

# Chi-square analysis for groups and income

library(readr)
data_filtro_2_personal <- read_delim("data_filtro_2_personal.csv", 
                                     delim = ";", escape_double = FALSE, trim_ws = TRUE)

library(readr)
data_filtro_2_prosocial <- read_delim("data_filtro_2_prosocial.csv", 
                                      delim = ";", escape_double = FALSE, trim_ws = TRUE)

per_inc <- data_filtro_2_personal$`ingreso_mensual:1`
per_inc <- as.data.frame(per_inc)
colnames(per_inc) <- "income"

pro_inc <- data_filtro_2_prosocial$`ingreso_mensual:1`
pro_inc <- as.data.frame(pro_inc)
colnames(pro_inc) <- "income"

per_inc$group <- c(rep("personal", 72))
pro_inc$group <- c(rep("prosocial", 76))

full_inc_data <- rbind(per_inc, pro_inc)
colnames(full_inc_data) <- c("income", "group")

table(full_inc_data$income, full_inc_data$group)

length(which(per_inc$income == 4))
length(which(pro_inc$income == 4))

ggplot(full_inc_data) +
  aes(x = group, fill = income) +
  geom_bar(position = "dodge")

fisher_test <- fisher.test(table(full_inc_data$income, full_inc_data$group))
fisher_test