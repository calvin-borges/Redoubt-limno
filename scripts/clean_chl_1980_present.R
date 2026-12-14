
setwd("C:/Users/Calvinborges/Desktop/Git upload/Redoubt-limno")
library(tidyverse)
library(readxl)


## this script can be used to clean and compile chl data. "chl.99_25.csv" is good and ready for R analysis. chloropphyll_1980_1996_messy.xlsx needs a lot of work. I wont get to it til spring.  If kyle or Dr.brett get in here please use this script to fix and commit/push back to github.

#bring in chl this one nice and tidy
chl.99.25<- read.csv("data/processed/chlorophyll/chl.99_25.csv")

#bring in this one it needs WORK ( lots of characters as numebers ie "66 m" instead of 66, lots of NA typed instead of is actual NA, <0.01 induces characters. probably quite a bit more too i havnt noticed.). 
chl.80.96<- read_xlsx("data/raw/chlorophyll_1980_1996_messy.xlsx")
