## analyse leaf nutrient data

## notes 2026-12-15
##' deciding to remove the intermediate samples from analysis as these 
##' are live only and are in different densities. These are therefore not a
##'  good comparison to the other samples 

##' split into diff streams
##'   leaf nutrients predict interactions
##'     leaf delta 13C as predictor of interaction strength/direction
##'     leaf CN as a predictor of interaction strength/direction
##'   
##'   leaf nutrients vary by treatment
##'     leaf %N as the response to microbe + water treatments (and density)
##'     
##'     delta 13C as the response to density (within intermediate Tx only)
##'     leaf %N as the response to density

##' does it make sense to include density 0 for the AII models?
##' I think it doesn't, unfortunately. it's fair game for nutrients alone
##' but dens 0 si not really a meaningful AII. 


# Set up ----------------------
library(car)
library(cowplot)

## read in data
source("1_data_cleaning/clean_CN_dat.R")
source("2_calculate_interactions/additive_intensity_index/calc_additive_intensity_index.R")

## join nutrient data with interactions
CN_final2 = CN_final %>%
  mutate(
    water = ifelse(
      water == 1, 
      "High",
      ifelse(
        water == 0.75, 
        "Intermediate",
        "Low")),
    microbe = ifelse(
      microbe == 1, 
      "Live", 
      "Sterilized"),
    ACAM = as.numeric(ACAM)
    )

CN_AII = left_join(
  brho_AII, 
  CN_final2, 
  by = c(
    "unique.ID",
    "block",
    "water",
    "microbe",
    "rep", 
    "ACAM")
  )

# int by nutr ----------
## check assumptions 
## select only the data needed
nut_int = CN_AII %>%
  filter(water != "Intermediate",
         !is.na(WtN),
         ACAM != 0)

hist(nut_int$NIntA)

## run models 
## is water stress related to interaction coefficient? 
min1 = lm(
  NIntA ~ delta13C + water + num.bg.indiv + microbe, 
  data = nut_int
)
summary(min1)
Anova(min1, type = 2)

## is leaf N related to interaction coefficients?
min2 = lm(
  NIntA ~ CN + water + microbe + num.bg.indiv, 
  data = nut_int
)
summary(min2)
Anova(min2, type = 2)


# nutr by trts ------------------
nut_trt = CN_AII %>%
  filter(water != "Intermediate",
         !is.na(WtN))

hist(nut_int$CN)
hist(nut_int$delta13C)

nut_trt %>%
  group_by(water, microbe, ACAM) %>%
  summarise(n_reps = n())

## does leaf CN vary between water  & microbe treatments?
mnt3 = lm(
  CN ~ water * microbe + num.bg.indiv,
  data = nut_int
)
summary(mnt3)
Anova(mnt3, type = 3)

## does leaf delta13C vary between water  & microbe treatments?
mnt4 = lm(
  delta13C ~ water * microbe + num.bg.indiv,
  data = nut_int
)
summary(mnt4)
Anova(mnt4, type = 3)

# dens by nutr ---------------
##'     delta 13C as the response to density (within intermediate Tx only)
##'     leaf CN as the response to density

## filter data 
dens_int = CN_AII %>%
  filter(water == "Intermediate",
         !is.na(WtN))

hist(dens_int$delta13C)
hist(dens_int$CN)
unique(dens_int$ACAM)

dens_int %>%
  group_by(water, microbe, ACAM) %>%
  summarise(n_reps = n())


## model ---------------------
## model water stress by density
md1 = lm(delta13C ~ num.bg.indiv, data = dens_int)
summary(md1)
Anova(md1)

## model leaf CN by density
md2 = lm(CN ~ num.bg.indiv, data = dens_int)
summary(md2)
Anova(md2)

# Clean Env ####
rm(m1, m2, CN_clean, CN_final, CN_final2, test)
