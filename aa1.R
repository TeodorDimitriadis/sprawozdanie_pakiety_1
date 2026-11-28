library(ggplot2)
library(tidyverse)
library(dplyr)
dane1 <- read_csv('C:/Users/Sonia/Desktop/stuff/sem5/pakiety_stat/speed-dating.csv')


summary(dane)
dane2 <- dane1 |> select(wave,gender,age,age_o,race,importance_same_race,samerace,field,attractive_o:shared_interests_o,attractive:ambition,attractive_partner:shared_interests_partner,interests_correlate,expected_happy_with_sd_people:expected_num_matches,like:guess_prob_liked,met:match)

dane4 <- filter(dane2,wave != 6 & wave != 7 & wave != 8 & wave != 9, wave != 12, importance_same_race > 6, like > 6)

wynik_cor <- cor(dane4$samerace, dane4$decision, method = "pearson")
print(wynik_cor)


dane5 <- filter(dane2,wave != 6 & wave != 7 & wave != 8 & wave != 9, wave != 12, importance_same_race > 6, samerace==0)

dane6 <- filter(dane2,wave != 6 & wave != 7 & wave != 8 & wave != 9, wave != 12, importance_same_race > 6, samerace==1)