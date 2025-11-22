# Power Analysis
install.packages("pwr")
library(pwr)
#Mann-Whitney
pwr.t.test(d=0.5, sig.level=0.05, power=0.80, type="two.sample",
alternative="greater")

#Non-parametric correction
round(50.1508*1.15,0)
