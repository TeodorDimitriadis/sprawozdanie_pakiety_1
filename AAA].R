---
  title: 'Sprawozdanie'
author: Sonia Mituś, Teodor Dimitriadis
date: 2026-11-28
format: pdf
---
  # Wstęp
  Głównym celem analizy jest zbadanie jak pewne cechy uczestników wpływają na rezultat szybkiej randki. Wykorzystane dane były zebrane w eksperymencie przeprowadzonym w latach 2002-2004 w Columbia Business School. Podczas tego eksperymentu uczestnicy brali udział w 4 minutowej randce po której wypełniali ankietę, oceniając drugą osobę i decydując czy zobaczyli by się z nią ponownie. Stawiamy pytania. Jak preferencja aby partner był tego samego pochodzenia wpływa na decyzje na temat partnera? Czy samoocena wpływa na decyzję drugiej osoby? Czy faktycznie przeciwieństwa się przyciągają?
  
  ## Opis zmiennych
  
  wave - numer serii randek [1,21] \
age - wiek uczestnika \
race - pochodzenie uczestnika \
samerace - czy uczestnicy są tego samego pochodzenia {0,1} \
importance_same_race - jak ważne jest pochodzenie partnera [0,10] \
attractive - samoocena dotycząca atrakcyjności [0,10] \
sincere - samoocena dotycząca szczerości [0,10] \
intelligence - samoocena dotycząca inteligencji [0,10] \
funny - samoocena dotycząca zabawności [0,10] \
ambition - samoocena dotycząca ambicji [0,10] \
attractive_partner - ocena atrakcyjności partnera [0,10] \
sincere_partner - ocena szczerości partnera [0,10] \
intelligence_partner - samoocena dotycząca inteligencji [0,10] \
funny_partner - ocena zabawności partnera [0,10] \
ambition_partner - ocena ambicji partnera [0,10] \
interest_corelate - korelacja zainteresowań uczestnika i jego partnera [0,10] \
like - jak podobał się partner [0,10] \
guess_prob_liked - jak prawdopodobne jest że partner polubił uczestnika [1-10] \
decision - czy uczestnik chce się spotkać ponownie \
decision_o - czy partner chce się spotkać ponownie \
match - czy oboje uczestników chce się spotkać ponownie \

Pomijamy dane z serii randek numer: 6,7,8,9,12, ponieważ przeprowadzane były na innych warunkach.

# Analiza 

```{r}
#| label: setup
#| include: false


library(ggplot2)
library(tidyverse)
library(dplyr)
dane1 <- read_csv('speed-dating.csv')
dane2 <- dane1 |> select(wave,age,race,samerace, importance_same_race,attractive:ambition,attractive_partner:shared_interests_partner,interests_correlate,like,guess_prob_liked,decision,decision_o,match)
dane3 <- filter(dane2,wave != 6 & wave != 7 & wave != 8 & wave != 9, wave != 12)
```

## Ogólna analiza
Aby móć lepiej zaprezentować wyniki naszych rozważań zwracamy uwagę na demografię i strukturę grupy. Jest to grupa młodych osób w większości w wieku od 20 do 30 lat. Struktura pochodzenia uczestników zaprezentowana jest na wykresie kołowym. Pozwala to na oszacowanie jakich grup społecznych tyczą się wyniki tej pracy. 

```{r}
#| echo: false
#| warning: false
#| message: false

match_percent <- sum(dane3[['match']], na.rm = TRUE) / length(dane3[['match']]) * 100
decision_percent <- sum(dane3[['decision']], na.rm = TRUE) / length(dane3[['decision']]) * 100

ggplot(dane3, aes(x = age)) +
  geom_histogram(bins = 20, fill = "blue", color = "white") +
  labs(title = "Rozkład wieku",
       x = "Wartość",
       y = "Liczba obserwacji")


df_race <- dane3 |>
  filter(!is.na(race)) |>
  count(race) |>
  mutate(procent = round(n / sum(n) * 100, 1))

ggplot(df_race, aes(x = "", y = n, fill = factor(race))) +
  geom_col(width = 1, color = "white") +
  coord_polar("y") +
  geom_text(aes(label = paste0(procent, "%")),
            position = position_stack(vjust = 0.5),
            color = "white", size = 4) +
  labs(title = "Struktura pochodzenia uczestników") +
  theme_void()
```


## Jak preferencja aby partner był tego samego pochodzenia wpływa na decyzje na temat partnera?

Uczestnikom eksperymentu zależało na różnych cechach u partnera. Wydzieliliśmy ze wszystkich uczestników tych, którym bardzo zależało, aby partner był tego samego pochodzenia oraz na takich dla których to praktycznie nie miało znaczenia. Najpierw sprawdziliśmy, że fakt tego samego pochodzenia lub nie dla pierwszej grupy jest zmienną zależną od decyzji na tak danego uczestnika, zaś dla drugiej grupy są niezależne. Możemy więc założyć, że uczestnicy podawali swoje prawdziwe preferencje. Rzeczywiście, dla pierwszej z tych grup, gdy uczestnik i partner byli innego pochodzenia, ci uczestnicy częściej odrzucali partnera. Co ciekawe, procent akceptacji partnera wyniósł [25?]%, co można uznać za dość wysoki wynik, biorąc pod uwagę, że ten czynnik miał być bardzo ważny. Ponadto, decyzje pozytywne dla pierwszej grupy, gdy partner był tego samego pochodzenia wyniosły [40?]% w porównaniu do [45?]% dla drugiej grupy dla obu możliwości co do pochodzenia.

```{r}
#| echo: false

dane_korelacje <- filter(select(dane3,race,samerace,importance_same_race,attractive_partner,intelligence_partner,funny_partner,decision))

dane_korelacje_race <- filter(dane_korelacje, !if_any(c(importance_same_race,samerace,decision), is.na))

```

```{r}
#| echo: false

# importance > 5
dane_korelacje_race_important <- filter(dane_korelacje_race, importance_same_race > 7)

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
  labs(title = "Rozkład decyzji dla samerace=0 i importance>7",
       x = "Decyzja",
       y = "Liczba obserwacji") 

ggplot(dane_korelacje_samerace1, aes(x = factor(decision))) +
  geom_bar(aes(y = after_stat(prop), group = 1),fill = "blue", width = 0.5) +
  scale_x_discrete(labels = c("0" = "Nie (0)", "1" = "Tak (1)")) +
  labs(title = "Rozkład decyzji dla samerace = 1 i importance>5 ",
       x = "Decyzja",
       y = "Liczba obserwacji")
```


```{r}
#| echo: false

# importance < 5
dane_korelacje_race_important0 <- filter(dane_korelacje_race, importance_same_race < 3)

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
  labs(title = "Rozkład decyzji dla samerace = 0 i importance<3",
       x = "Decyzja",
       y = "Liczba obserwacji") 

ggplot(dane_korelacje_samerace10, aes(x = factor(decision))) +
  geom_bar(aes(y = after_stat(prop), group = 1),fill = "blue", width = 0.5) +
  scale_x_discrete(labels = c("0" = "Nie (0)", "1" = "Tak (1)")) +
  labs(title = "Rozkład decyzji dla samerace = 1 i importance<5",
       x = "Decyzja",
       y = "Liczba obserwacji")
```


## Czy samoocena wpływa na decyzję drugiej osoby?

Uczestnicy różnili się między sobą tym, jak postrzegali samych siebie oraz swoje szanse u drugiej osoby. Wydzieliliśmy ze wszystkich uczestników dwie przeciwne grupy: osoby o wyraźnie niższej od śedniej samoocenie (zarówno pod względem własnych cech, jak i przewidywanej szans u drugiej osoby) oraz osoby o wyższej samoocenie, pewne swojego powodzenia. Następnie sprawdziliśmy, jak te dwie postawy przekładają się na decyzje podejmowane przez drugą stronę. Zestawienie wyborów pokazuje, czy pewność siebie faktycznie przyciąga i zwiększa szansę na otrzymanie odpowiedzi pozytywnej, czy też osoby z niższym poczuciem własnej wartości są oceniane równie przychylnie. Co ciekawe, w grupie o wysokiej samoocenie odsetek decyzji na tak ze strony partnera jest wyraźnie wyższy niż w grupie o niskiej samoocenie, co sugeruje, że sposób, w jaki postrzegamy samych siebie, może rzutować na nasz odbiór podczas krótkiego spotkania.

```{r}
#| echo: false

sr_cecha <- mean(dane3$attractive, na.rm = TRUE) + 
  mean(dane3$sincere, na.rm = TRUE) + 
  mean(dane3$intelligence, na.rm = TRUE) + 
  mean(dane3$funny, na.rm = TRUE) + 
  mean(dane3$ambition, na.rm = TRUE)

sr_like <- mean(dane3$guess_prob_liked, na.rm = TRUE)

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
```

## przeciwienstwa

Często mówi się, że przeciwieństwa się przyciągają. Aby zweryfikować to powiedzenie, wydzieliliśmy z badanych osób pary stanowiące wyraźne przeciwieństwa – czyli takie, w których uczestnicy znajdowali się po przeciwnych stronach średniej pod względem poczucia humoru, inteligencji oraz ambicji, a dodatkowo mieli niepowiązane zainteresowania. Następnie porównaliśmy odsetek obustronnych decyzji pozytywnych w tej grupie z wynikiem dla całej populacji. Zestawienie to pozwala ocenić, czy brak podobieństwa faktycznie zwiększa szansę na chęć ponownego spotkania, czy raczej stanowi barierę utrudniającą nawiązanie nici porozumienia w trakcie krótkiej rozmowy.

```{r}
#| echo: false

sr_fun <- mean(dane3$funny, na.rm = TRUE)
sr_int <- mean(dane3$intelligence, na.rm = TRUE)
sr_amb <- mean(dane3$ambition, na.rm = TRUE)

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
  scale_fill_manual(values = c("Cała populacja" = "darkseagreen1", 
                               "Grupa przeciwieństw" = "deeppink")) +
  
  scale_y_continuous(labels = scales::percent_format(accuracy = 1)) + 
  labs(title = "Porównanie odsetka obustronnych decyzji pozytywnych",
       x = "Grupa",
       y = "Odsetek obustronnych decyzji pozytywnych") +
  theme_minimal() +
  theme(legend.position = "none")
```

# Podsumowanie

Przeprowadzona analiza danych z eksperymentu szybkich randek pozwoliła zweryfikować trzy postawione na wstępie pytania badawcze i pokazała, jak różne czynniki wpływają na decyzje podejmowane po krótkim, czterominutowym spotkaniu. Po pierwsze, deklarowane preferencje dotyczące pochodzenia partnera znajdują odzwierciedlenie w rzeczywistych wyborach – osoby, dla których ten aspekt był istotny, wyraźnie częściej odrzucały partnerów innego pochodzenia, choć mimo to odsetek akceptacji w tej grupie pozostał zauważalny. Po drugie, samoocena uczestników ma związek z tym, jak są oni odbierani przez drugą stronę – osoby pewniejsze siebie i swoich cech częściej uzyskiwały pozytywną decyzję od partnera niż osoby z niską samooceną. Po trzecie, popularne powiedzenie o przyciąganiu się przeciwieństw nie znalazło potwierdzenia w danych, ponieważ pary silnie różniące się pod względem cech i zainteresowań osiągały wyraźnie niższy odsetek obustronnych dopasowań niż cała badana populacja.