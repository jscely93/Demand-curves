#load packages
install.packages(c("beezdemand", "knitr", "tidyverse", "dplyr", "ggpubr", "gtools", "psych", "effsize", "car"))


library(beezdemand)
library(knitr)
library(tidyverse)
library(dplyr)
library(ggpubr)
library(gtools)
library(psych)
library(effsize)
library(car)


library(readr)
gasto_personal <- read_delim("data_personal_id_p_c.csv", 
                             delim = ";", escape_double = FALSE, trim_ws = TRUE)
gasto_per_meancol <- colMeans(gasto_personal)
gasto_personal <- rbind(gasto_personal, gasto_per_meancol)
means_gas_per <- gasto_personal[73,]
means_long_per <- tidyr::gather(means_gas_per, price, consumption, -id)
means_long_per <- arrange(means_long_per, id)
means_long_per$price <- as.numeric(means_long_per$price)
means_long_per$consumption <- as.numeric(means_long_per$consumption)
scatterplot(x = means_long_per$consumption, y = means_long_per$price)
scatterplot(x = log(means_long_per$consumption), y = log(means_long_per$price))


library(readr)
gasto_prosocial <- read_delim("data_prosocial_id_p_c.csv", 
                              delim = ";", escape_double = FALSE, trim_ws = TRUE)

gasto_pro_meancol <- colMeans(gasto_prosocial)
gasto_prosocial <- rbind(gasto_prosocial, gasto_pro_meancol)
means_gas_pro <- gasto_prosocial[77,]
means_long_pro <- tidyr::gather(means_gas_pro, price, consumption, -id)
means_long_pro <- arrange(means_long_pro, id)
means_long_pro$price <- as.numeric(means_long_pro$price)
means_long_pro$consumption <- as.numeric(means_long_pro$consumption)
scatterplot(x = means_long_pro$consumption, y = means_long_pro$price)
scatterplot(x = log(means_long_pro$consumption), y = log(means_long_pro$price))
