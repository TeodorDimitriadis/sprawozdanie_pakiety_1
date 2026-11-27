library(ggplot2)
library(tidyverse)
library(dplyr)
dane1 <- read_csv('speed-dating.csv')
dane2 <- dane1 |> select(wave,gender,age,age_o,race,importance_same_race,field,pref_o_attractive:pref_o_shared_interests,attractive_o:shared_interests_o,attractive_important:shared_interests_important,attractive:ambition,attractive_partner:shared_interests_partner,interests_correlate,expected_happy_with_sd_people:expected_num_matches,like:guess_prob_liked,met:match)
dane3 <- filter(dane2,wave != 6 & wave != 7 & wave != 8 & wave != 9, wave != 12)

#colSums(is.na(dane3))
#dane <- filter(dane3, !if_any(c(importance_same_race,), is.na))


#matematyka_aaa <- filter(select(dane,field,match),(field == 'physics' | field == 'physics [astrophysics]'))
#matematyka_aaa <- filter(select(dane,field,match),(field == 'physics' | field == 'physics [astrophysics]') & match == 1)
#summary(matematyka_aaa)