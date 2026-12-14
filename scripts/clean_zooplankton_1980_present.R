library(tidyverse)
library(janitor)
library (readr)
library(readxl)
library(writexl)
# Calvin Borges calvin.borges@usda.gov
#12/14/2026
#
## This script takes 3 different zooplankton files, deals with NA's and 0's, renames and joins together.

# CAUTION!! Note that biomasses, densities and lengths in 23_25 have been summed into total= "ovigerous + non-ovigerous"  (see # code below) this transformation is not applicable to 1999-2018 (inverte inc years) but NEEDS to be applied to 1980-1999 data( adfg lab years) (1980_2018 long is thus inaccurate in period 1980-1999). On the list to fix cb.12.14.26

#combine ovig and non ovigs
## talked with heather finkle and combinations here are
# denisty= density+ ovig density
#biomass= biomass + biomass
# length = (density*length) + (ovig density* ovig length)/ (density+ ovig density)

#zoo.dat<-zoo.select %>% 
#  mutate(bosmina_dens= rowSums( across( c(bosmina_density, `ovig. bosmina_density`)),na.rm=TRUE),
#         bosmina_biomass= rowSums(across(c(bosmina_biomass, `ovig. bosmina_biomass`)),na.rm=TRUE),
#         daphnia_density= rowSums(across(c(`daphnia l._density`, `ovig. daphnia l._density`)), na.rm=TRUE),
 #        daphnia_biomass= rowSums( across(c(`daphnia l._biomass`, `ovig. daphnia l._biomass`)), na.rm=TRUE))


#set wd
setwd("C:/Users/Calvinborges/Desktop/Git upload")
# read data
z.1980_2018<- read_xlsx("Redoubt-limno/data/processed/zooplankton/1980_2018_long.xlsx") 
z.2020_22<-read.csv("Redoubt-limno/data/processed/zooplankton/clean_2020_2022.csv")
z.23_25<- read.csv("Redoubt-limno/data/processed/zooplankton/clean_23_25_zoo.length.density.biomass.csv")

#check names
str(z.1980_2018)
str(z.2020_22)
str(z.23_25)

#fix discrepancies in naming convention 
z.1980_2018<-z.1980_2018 %>% 
  mutate(Cyclops_biomass= as.numeric(Cyclops_biomass),
         Bosmina_length= as.numeric(Bosmina_length),
         Bosmina_biomass=as.numeric(Bosmina_biomass))
z.23_25<-z.23_25 %>% 
  rename( Station= station,
          Month= month,
          Daphnia_length= daphnia_length_adj,
          Daphnia_density= daphnia_density,
          Daphnia_biomass= daphnia_biomass,
          Bosmina_density= bosmina_dens,
          Bosmina_length= bosmina_length_adj,
          Bosmina_biomass= bosmina_biomass,
          Cyclops_biomass= cyclops_biomass,
          Cyclops_density= cyclops_density,
          Cyclops_length= cyclops_length)
#bind
z.dat<-bind_rows(z.1980_2018,z.2020_22,z.23_25)
#qaqc
# check to see how many entires in each year/ save for comparison later
qaqc.1<-z.dat %>% 
  count(Year)
## qaqc notes: turn any length 0's into Na's
# turn any Na's in density into 0's conditional on if that station was sampled truly.

#okay first fill na's with 0's if another density present (remove False NA's density)
z.qaqc<-z.dat %>% 
  mutate( across(c(Bosmina_density, Cyclops_density, Daphnia_density), ~if_else(is.na(.)& if_any(c(Daphnia_density, Bosmina_density, Cyclops_density),~!is.na(.x) ),0,.)))

#then lets turn 0's for length into na/s
z.qaqc <- z.qaqc %>%
  mutate(
    across(
      c(Bosmina_length, Cyclops_length, Daphnia_length),
      ~ na_if(., 0)
    )
  )
#then lets ensure that biomasses are 0 if desnities are 0
z.qaqc <- z.qaqc %>%
  mutate(Bosmina_biomass= case_when(Bosmina_density==0~0,
                                    TRUE~ Bosmina_biomass),
         Cyclops_biomass= case_when(Cyclops_density==0~ 0,
                                    TRUE~Cyclops_biomass),
         Daphnia_biomass= case_when(Daphnia_density==0~ 0,
                                    TRUE~Daphnia_biomass)) #okay this is behaving well with na,s

#okay redo count
qaqc.2<-z.qaqc %>% 
  count(Year)
all.equal(qaqc.1, qaqc.2) # true 

#write out
write.csv(z.qaqc, "C:/Users/Calvinborges/Desktop/Git upload/Redoubt-limno/data/processed/zoo.1980.2025.clean.csv")
#output is z.qaqc: a time series of NA and 0 corrected length, biomass, densities of 3 dominant zoo's at redoubt. Note that this excludes rare species that are only present in 1980-199 and ~2023-2025 data. Also see note above about ovig and non ovig in 1980-1999
