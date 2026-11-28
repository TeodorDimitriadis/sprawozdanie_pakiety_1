library(ggplot2)
library(tidyverse)
library(dplyr)
dane1 <- read_csv('C:/Users/Sonia/Desktop/stuff/sem5/pakiety_stat/speed-dating.csv')
dane2 <- dane1 |> select(wave,gender,age,age_o,race,race_o, samerace, importance_same_race,field,attractive_o:shared_interests_o,attractive:ambition,attractive_partner:shared_interests_partner,interests_correlate,like:guess_prob_liked,met:match)
dane3 <- filter(dane2,wave != 6 & wave != 7 & wave != 8 & wave != 9, wave != 12)


#-----------------------------------------------------------------------------------------------------------
sr_cecha <- mean(dane3$attractive, na.rm = TRUE) + 
  mean(dane3$sincere, na.rm = TRUE) + 
  mean(dane3$intelligence, na.rm = TRUE) + 
  mean(dane3$funny, na.rm = TRUE) + 
  mean(dane3$ambition, na.rm = TRUE)

sr_like <- mean(dane3$guess_prob_liked, na.rm = TRUE)


colSums(is.na(dane3))
dane4 <- filter(dane3, !if_any(c(attractive,sincere,intelligence,funny,ambition), is.na))

grupa_low <- filter(dane4, attractive + sincere + intelligence + funny + ambition < sr_cecha - 5, guess_prob_liked < sr_like - 1)

grupa_high <- filter(dane4, attractive + sincere + intelligence + funny + ambition > sr_cecha + 5, guess_prob_liked > sr_like + 1)

grupa_low$grupa <- "Grupa z niską samooceną"
grupa_high$grupa <- "Grupa z wysoką samooceną"
razem_grupy <- bind_rows(grupa_low, grupa_high)

ggplot(razem_grupy, aes(x = decision_o, fill = grupa)) +
  geom_histogram(position = position_dodge(width = 0.7), width = 0.5, alpha = 0.9, bins = 2, color = "black") +
  
  scale_x_continuous(
    breaks = c(0, 1),         
    labels = c("NIE", "TAK")     
  ) +

scale_fill_manual(values = c("Grupa z niską samooceną" = "purple", "Grupa z wysoką samooceną" = "plum1")) +
  labs(title = "Porównanie wyborów partnera/partnerki względem samooceny",
       x = "Decyzja",
       y = "Liczność") +
  theme_minimal()


#-----------------------------------------------------------------------------------------------------------
sr_fun <- mean(dane3$funny, na.rm = TRUE)
sr_int <- mean(dane3$intelligence, na.rm = TRUE)
sr_amb <- mean(dane3$ambition, na.rm = TRUE)

colSums(is.na(dane3))
dane5 <- filter(dane3, !if_any(c(attractive,sincere,intelligence,funny,ambition,
                                 attractive_partner,sincere_partner,intelligence_partner,funny_partner,ambition_partner), is.na))

grupa_przeciwni <- filter(dane5, (funny > sr_fun & funny_partner < sr_fun  | funny < sr_fun & funny_partner > sr_fun),
                          (intelligence > sr_int & intelligence_partner < sr_int  | intelligence < sr_int & intelligence_partner > sr_int),
                          (ambition > sr_amb & ambition_partner < sr_amb  | ambition < sr_amb & ambition_partner > sr_amb),
                          interests_correlate < 0)


porownanie_df <- data.frame(
  Populacja = c("Cała populacja", "Grupa przeciwieństw"),
  Stosunek_Match = c(mean(dane3$match, na.rm = TRUE), 
                     mean(grupa_przeciwni$match, na.rm = TRUE))
)

ggplot(porownanie_df, aes(x = Populacja, y = Stosunek_Match, fill = Populacja)) +
  geom_bar(stat = "identity", width = 0.5, color = "black", alpha = 0.8) +
  
  # --- TUTAJ DODAJESZ WŁASNE KOLORY ---
  scale_fill_manual(values = c("Cała populacja" = "darkseagreen1", 
                               "Grupa przeciwieństw" = "deeppink")) +
  # -----------------------------------

scale_y_continuous(labels = scales::percent_format(accuracy = 1)) + 
  labs(title = "Porównanie odsetka obustronnych decyzji pozytywnych",
       x = "Grupa",
       y = "Odsetek obustronnych decyzji pozytywnych") +
  theme_minimal() +
  theme(legend.position = "none")



