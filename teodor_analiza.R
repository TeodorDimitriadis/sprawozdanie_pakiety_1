library(ggplot2)
library(tidyverse)
library(dplyr)
dane1 <- read_csv('speed-dating.csv')
dane2 <- dane1 |> select(wave,gender,age,age_o,race,race_o, samerace, importance_same_race,field,attractive_o:shared_interests_o,attractive:ambition,attractive_partner:shared_interests_partner,interests_correlate,like:guess_prob_liked,met:match)
dane3 <- filter(dane2,wave != 6 & wave != 7 & wave != 8 & wave != 9, wave != 12)

#colSums(is.na(dane3))
#dane <- filter(dane3, !if_any(c(importance_same_race,), is.na))


#matematyka_aaa <- filter(select(dane,field,match),(field == 'physics' | field == 'physics [astrophysics]'))
#matematyka_aaa <- filter(select(dane,field,match),(field == 'physics' | field == 'physics [astrophysics]') & match == 1)
#summary(matematyka_aaa)