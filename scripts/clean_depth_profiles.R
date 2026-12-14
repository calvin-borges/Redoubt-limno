library(tidyverse)
library(readxl)
setwd("C:/Users/Calvinborges/Desktop/Git upload/Redoubt-limno")

#goal of this script is to create a temp variable to use as a covariate in other analyses. i will take the average between 1m and 20m. This both trims any junk data around 0m which I believe the old methods are suspect too,  and  newer methods at redoubt only take temp to 20m.

#first bring in new data: this triggers warnings which need to inspect.
dat<- read_excel("data/processed/depth_temp_profiles/Depth_profiles_1980-2025.xlsx", 
                 col_types = c("numeric", "date", "numeric", 
                               "numeric", "numeric", "numeric", 
                               "numeric", "numeric", "numeric", 
                               "numeric", "numeric", "numeric", 
                               "numeric", "numeric", "numeric", 
                               "numeric"))
# below is code i copied from my 604 project, which I will go through and update
dat<-dat %>% 
  select(Date, `Temp ©`, `Depth (m)`, Station) %>% 
  filter(Date>= '1999-01-01') %>% 
  mutate (Date=as.Date(Date)) %>% 
  mutate(Julian_Day= yday(Date),
         year=year(Date),
         month= as.factor(month(Date)))