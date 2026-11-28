library(ggplot2)
library(tidyverse)
library(dplyr)
dane1 <- read_csv('speed-dating.csv')
dane2 <- dane1 |> select(wave,gender,age,age_o,race,race_o, samerace, importance_same_race,field,attractive_o:shared_interests_o,attractive:ambition,attractive_partner:shared_interests_partner,interests_correlate,like:guess_prob_liked,met:match)
dane3 <- filter(dane2,wave != 6 & wave != 7 & wave != 8 & wave != 9, wave != 12)

dane_korelacje <- filter(select(dane,race,race_o,samerace,importance_same_race,attractive_partner,intelligence_partner,funny_partner,decision))
## ogolne
ggplot(dane3, aes(x = age)) +
  geom_histogram(bins = 20, fill = "blue", color = "white") +
  labs(title = "Rozkład wieku",
       x = "Wartość",
       y = "Liczba obserwacji") +
  theme_minimal()

match_percent <- sum(dane3[['match']], na.rm = TRUE) / length(dane3[['match']])

df_race <- dane %>%
  filter(!is.na(race)) %>%
  count(race) %>%
  mutate(procent = round(n / sum(n) * 100, 1))

ggplot(df_race, aes(x = "", y = n, fill = factor(race))) +
  geom_col(width = 1, color = "white") +
  coord_polar("y") +
  geom_text(aes(label = ifelse(procent >= 3, paste0(procent, "%"), "")),
            position = position_stack(vjust = 0.5),
            color = "white", size = 4, fontface = "bold") +
  scale_fill_brewer(palette = "Set2",
                    labels = c("1" = "Black / African American",
                               "2" = "European / Caucasian",
                               "3" = "Latino / Hispanic",
                               "4" = "Asian / Pacific Islander",
                               "5" = "Native American",
                               "6" = "Other"),
                    name = "Rasa") +
  labs(title = "Struktura rasowa uczestników") +
  theme_void()
## race

dane_korelacje_race <- filter(dane_korelacje, !if_any(c(importance_same_race,samerace,decision), is.na))

# importance >5
dane_korelacje_race_important <- filter(dane_korelacje_race, importance_same_race > 5)

# korelacja,testy, warunek cochrana
X <- dane_korelacje_race_important[['samerace']]
Y <- dane_korelacje_race_important[['decision']]
mcc <- cor(X,Y)

expected <- chisq.test(X,Y)$expected

test <- chisq.test(X,Y)

dane_korelacje_samerace0 <- filter(dane_korelacje_race_important, samerace == 0)
dane_korelacje_samerace1 <- filter(dane_korelacje_race_important, samerace == 1)

ggplot(dane_korelacje_samerace0, aes(x = factor(decision))) +
  geom_bar(aes(y = after_stat(prop), group = 1),fill = "blue", width = 0.5) +
  scale_x_discrete(labels = c("0" = "Nie (0)", "1" = "Tak (1)")) +
  labs(title = "Rozkład decyzji dla samerace=0 i importance>5",
       x = "Decyzja",
       y = "Liczba obserwacji") 

ggplot(dane_korelacje_samerace1, aes(x = factor(decision))) +
  geom_bar(aes(y = after_stat(prop), group = 1),fill = "blue", width = 0.5) +
  scale_x_discrete(labels = c("0" = "Nie (0)", "1" = "Tak (1)")) +
  labs(title = "Rozkład decyzji dla samerace = 1 i importance>5 ",
       x = "Decyzja",
       y = "Liczba obserwacji") 

# importance < 5
dane_korelacje_race_important0 <- filter(dane_korelacje_race, importance_same_race < 5)

# korelacja,testy, warunek cochrana
X0 <- dane_korelacje_race_important0[['samerace']]
Y0 <- dane_korelacje_race_important0[['decision']]
mcc0 <- cor(X0,Y0)

expected0 <- chisq.test(X0,Y0)$expected

test0 <- chisq.test(X0,Y0)

dane_korelacje_samerace00 <- filter(dane_korelacje_race_important0, samerace == 0)
dane_korelacje_samerace10 <- filter(dane_korelacje_race_important0, samerace == 1)

ggplot(dane_korelacje_samerace00, aes(x = factor(decision))) +
  geom_bar(aes(y = after_stat(prop), group = 1),fill = "blue", width = 0.5) +
  scale_x_discrete(labels = c("0" = "Nie (0)", "1" = "Tak (1)")) +
  labs(title = "Rozkład decyzji dla samerace = 0 i importance<5",
       x = "Decyzja",
       y = "Liczba obserwacji") 

ggplot(dane_korelacje_samerace10, aes(x = factor(decision))) +
  geom_bar(aes(y = after_stat(prop), group = 1),fill = "blue", width = 0.5) +
  scale_x_discrete(labels = c("0" = "Nie (0)", "1" = "Tak (1)")) +
  labs(title = "Rozkład decyzji dla samerace = 1 i importance<5",
       x = "Decyzja",
       y = "Liczba obserwacji")
  
