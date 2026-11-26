#####################
# load libraries
# set wd
# clear global .envir
#####################

# remove objects
rm(list=ls())
# detach all libraries
detachAllPackages <- function() {
  basic.packages <- c("package:stats", "package:graphics", "package:grDevices", "package:utils", "package:datasets", "package:methods", "package:base")
  package.list <- search()[ifelse(unlist(gregexpr("package:", search()))==1, TRUE, FALSE)]
  package.list <- setdiff(package.list, basic.packages)
  if (length(package.list)>0)  for (package in package.list) detach(package,  character.only=TRUE)
}
detachAllPackages()

# load libraries
pkgTest <- function(pkg){
  new.pkg <- pkg[!(pkg %in% installed.packages()[,  "Package"])]
  if (length(new.pkg)) 
    install.packages(new.pkg,  dependencies = TRUE)
  sapply(pkg,  require,  character.only = TRUE)
}

# here is where you load any necessary packages
# ex: stringr
lapply(c("car"),  pkgTest)
install.packages("stargazer")

# set wd for current folder
setwd(dirname(rstudioapi::getActiveDocumentContext()$path))

install.packages("car")
library(car)
library(stargazer)
data(Prestige)
help(Prestige)

#start1.1
View(Prestige)
Prestige$professional <- ifelse(Prestige$type == "prof", 1,
                                ifelse(Prestige$type == "bc" | Prestige$type == "wc", 0, NA))
View(Prestige)
#end1.1

#	Run a linear model with prestige} as an outcome and income}, 
#professional}, and the interaction of the two as predictors (Note: 
#this is a continuous $\times$ dummy interaction
#start1.2

prestige_reg <- lm(prestige ~ income + professional +
                     income:professional, data = Prestige)
stargazer(prestige_reg, type = "latex",  out = "prestige_reg.tex")
#end1.2

#start1.3
summary(prestige_reg)
#end1.3



#start2.1
precinct_coef <- 0.042
precinct_se <- 0.016
#start_ts

#find test stat 
precinct_coef <- 0.042
precinct_se <- 0.016

t_stat <- precinct_coef/ precinct_se
t_stat

#end_ts

#start_pval

#find p val

p_value <- 2 * pt(-abs(t_stat), df = 128)

p_value

#end_pval

#end2.1

#start2.2
n_precinct_coef <- 0.042
n_precinct_se <- 0.013
#start_ts_n

#find test stat 
n_precinct_coef <- 0.042
n_precinct_se <- 0.013

n_t_stat <- n_precinct_coef/ n_precinct_se
n_t_stat

#end_ts_n

#start_pval_n

#find p val

n_p_value <- 2 * pt(-abs(n_t_stat), df = 128)

n_p_value

#end_pval_n
#end2.2


