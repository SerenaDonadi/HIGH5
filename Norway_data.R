rm(list=ls())

# prioritize your user library but still keep access to system packages
.libPaths(c("C:/NoBackup/sedi/R/x86_64-w64-mingw32-library/4.5",
            "C:/Program Files/R/R-4.5.1/library"))


dir.exists("C:/RprojectsSerena/HIGH5_analyses")
setwd("C:/RprojectsSerena/HIGH5_analyses")

#### To save the R environment ####
# press the save button in the "Environment" window here on the right.Or (but noit sure it works as well), run this script at the end of your session:
save.image(file = "my_environment.RData")
# When you reopen your project, you can restore the environment by clicking on that file in the "Files" window here on the bottom
# right, or maybe by using this script (not sure it works well):
load("my_environment.RData")
# Remember to save your script files separately, as the .RData file only contains the objects in your environment, not the code itself.

# Libraries ---------------------------------------------------------------

#library(tidyverse)
library(ggplot2)
#library(plyr)
library(dplyr)
#library(tidyr)
library(gplots)
library(lattice)
library(nlme)
# library(MASS) # potenital name clash problem for function select in dplyr
library(piecewiseSEM)
library(lme4)
library(car)
library(visreg)
library(mgcv)
library(ggeffects)

library(ExcelFunctionsR)

#####
# Read Datasets
#####

# if ANSI doesn't work, try: encoding = "UTF-8", or encoding ="ISO-8859-1", or "latin1"

# to calculate the probability of a file of being encoded in several encodings
#library(readr)
#guess_encoding("SERS_20250522_Jamtland_Filtered.csv", n_max = 1000)
# try both encoding = "" and fileEncoding = ""

atna <- read.csv2("Atna.csv",fileEncoding="ISO-8859-1", header=TRUE, sep=",", dec=".") 
head(atna)

vikedal <- read.csv2("Vikedal_dd2.csv",fileEncoding="ISO-8859-1", header=TRUE, sep=",", dec=".") 
summary(vikedal)

##### fix variables and subsets ####

### atna
# check response variable:
summary(atna$Density)

# filter data so that I retain only density of trout 0+:
atna_trout0<-filter(atna, Species == "Brown_trout_0")

# how many years per site: good coverage, all four sites will be included in the estimations of breakpoints
table(atna_trout0$Site, atna_trout0$Year)

### vikedal
summary(vikedal$yoy_density)
summary(vikedal$area)

# If I wanted to retain only samples where the fished area was >=48: from 538 to 320 replicates
vikedal_area48<-filter(vikedal, area >= 48)
summary(vikedal_area48$area)

# how many years per site: some sites have too few replicates
table(vikedal_area48$site, vikedal_area48$year)

# explore hierarchical spatial and temporal structure. (No NEED TO RUN THE SCRIPT FOR ANALYSES)
# how many years per site? first and last year of sampling?
site_years<-vikedal_area48 %>% 
  group_by(site) %>% 
  summarise(n_dinstic_years = n_distinct(year),
            first_year = min(year),
            last_year = max(year)) %>% 
  arrange(desc(n_dinstic_years))
print(site_years)

mean(site_years$first_year)
median(site_years$first_year)
mean(site_years$last_year)
median(site_years$last_year)
mean(site_years$n_dinstic_years)
median(site_years$n_dinstic_years)

# only 5 sites have less than 8 years of sampling. 
# Remove them, but keep site with 8 years

# see question for Norwigians in the readme file

