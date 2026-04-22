
#Temat pracy: rzepis na sukces: Co decyduje o tym, że film staje się kasowym hitem lub ulubieńcem krytyków?

#Pytania pomocnicze 

#1 Jak wygląda "typowy" film w analizowanym zbiorze? 
#2 Które gatunki filmowe dominują w produkcji kinowej?
#3 "Return on Investment" – które gatunki sie najbardziej oplacaja? 
#4 Czy pieniądze dają szczęście (producentom)? Zależność między budżetem a przychodem.
#5 Czy długość filmu ma wpływ na ocenę widzów?
#6 Jak zmieniała się popularność poszczególnych gatunków na przestrzeni lat?
#7 Co z czym się wiąże? Macierz korelacji zmiennych numerycznych.
#8 Hipoteza: "Widzowie wyżej oceniają filmy długometrażowe ('epickie') niż filmy o standardowej długości."
#9 Model


#Pakiety 
library(dplyr)
library(DescTools)
library(tidyverse)
library(ggplot2)
library(stringr)
library(scales)
library(ggcorrplot)
#Wczytanie danych


movies_data = read_csv('movies.csv')
movies_data = movies_data[movies_data$vote_count >= 100,]
print(colnames(movies_data))

#1 Jak wygląda "typowy" film w analizowanym zbiorze? 

srednia_runtime = mean(movies_data$runtime[movies_data$runtime > 0],na.rm=T)
srednia_budget = mean(movies_data$budget[movies_data$budget > 0],na.rm=T)
srednia_vote_average = mean(movies_data$vote_average[movies_data$vote_average > 0],na.rm=T)

mediana_runtime = median(movies_data$runtime[movies_data$runtime > 0],na.rm=T)
mediana_budget = median(movies_data$budget[movies_data$budget > 0],na.rm=T)
mediana_vote_average = median(movies_data$vote_average[movies_data$vote_average > 0],na.rm=T)

mode_runtime = Mode(movies_data$runtime[movies_data$runtime > 0],na.rm=T)
mode_budget = Mode(movies_data$budget[movies_data$budget > 0],na.rm=T)
mode_vote_average = Mode(movies_data$vote_average[movies_data$vote_average > 0],na.rm=T)

sprintf("Typowy Film")
sprintf("Budzet, Srednia: %f, Mediana: %f, Moda: %f",srednia_budget,mediana_budget,mode_budget)
sprintf("Dlugosc, Srednia: %f, Mediana: %f, Moda: %f",srednia_runtime,mediana_runtime,mode_runtime)
sprintf("Srednia Ocen, Srednia: %f, Mediana: %f, Moda: %f",srednia_vote_average,mediana_vote_average,mode_vote_average)

#2 Które gatunki filmowe dominują w produkcji kinowej?

movies_2 = movies_data
movies_2 = movies_2 %>%
  mutate(genres = str_remove_all(genres, "\\[|\\]")) %>% 
  separate_rows(genres,sep=",") %>% 
  mutate(genres= trimws(genres))

genre_count = as.data.frame(table(movies_2$genres))
genre_count = sort_by(genre_count,genre_count$Freq,decreasing = T)
first = as.character(genre_count$Var1[1])
second = as.character(genre_count$Var1[2])
third =as.character(genre_count$Var1[3])

sprintf("Trzy najczesciej wybierane gatunki to: %s, %s, %s",first,second,third)

#3 "Return on Investment" – które gatunki sie najbardziej oplacaja? 

movies_3 = movies_2[movies_2$budget > 0 & movies_2$revenue>0,]
movies_3$ROI = (movies_3$revenue - movies_3$budget) / movies_3$budget

movies_3_1 = movies_3 %>%
  group_by(genres) %>%
  summarise (
    median_roi = median(ROI,na.rm=T),
    count = n()
  ) %>%
  filter(count>50) %>%
  arrange(desc(median_roi))

highest_roi = movies_3_1$genres[1] 
lowest_roi = movies_3_1$genres[17]

sprintf("Gatunek z najmniejszym ROI to: %s. Z kolei Gatunek z najwiekszym ROI to: %s",lowest_roi,highest_roi)

#4 Czy pieniądze dają szczęście (producentom)? Zależność między budżetem a przychodem.

movies_4 = movies_data[movies_data$budget>0 & movies_data$revenue >0 & movies_data$budget<100000000,]

ggplot(movies_4,aes(x=budget,y=revenue)) +
  geom_point(color='red',alpha=0.3)+
  geom_smooth(method='lm')+
  scale_y_continuous(labels = label_number(suffix = " M", scale = 1e-6)) + 
  scale_x_continuous(labels = label_number(suffix = " M", scale = 1e-6)) +
  labs(
    x='Budget',
    y='Revenue',
    title="Budget VS Revenue"
  )+
  theme_minimal()

print("Analiza wykresu punktowego wykazuje wyraźną dodatnią korelację liniową między nakładami finansowymi a przychodami. Jednakże, duży rozrzut punktów przy wyższych wartościach budżetu sugeruje, że budżet jest tylko jednym z czynników sukcesu, a ryzyko inwestycyjne rośnie wraz ze skalą produkcji. Szczególną uwagę zwracają przypadki filmów niskobudżetowych, które osiągnęły przychody powyżej 600 mln USD, co sugeruje wysoką efektywność marketingową lub unikalność treści.")

#5 Czy długość filmu ma wpływ na ocenę widzów?

movies_5 = movies_data[movies_data$vote_average > 0 & movies_data$runtime > 0,]
movies_5$lengths = cut(movies_5$runtime,breaks=c(-Inf,90,120,Inf),labels=c("Short","Medium","Long"),right=F) 
movies_5 = movies_5 %>% filter(!is.na(lengths))
                               
ggplot(movies_5,aes(x=lengths,y=vote_average)) +
  geom_boxplot()+
  labs(
    x='Length',
    y='Vote_AVG',
    title='Czy dlugosc filmu ma wplyw na ocene widzow?'
  ) +
  theme_minimal()

print("Istnieje dodatnia korelacja między długością filmu a jego oceną. Filmy trwające powyżej 120 minut są oceniane najlepiej, podczas gdy filmy poniżej 2 godzin osiągają zbliżone, wyraźnie niższe wyniki")

#6 Jak zmieniała się popularność poszczególnych gatunków na przestrzeni lat?

movies_6 = movies_2
movies_6$release_date = as.Date(movies_6$release_date)
movies_6$year = as.numeric(format(movies_6$release_date,"%Y"))
movies_6$decade = (movies_6$year %/% 10) * 10

movies_6_clean <- movies_6 %>%
  filter(!is.na(decade) & decade >=1940) %>%
  filter(genres %in% c("'Action'", "'Comedy'", "'Drama'", "'Horror'", "'Science Fiction'"))


ggplot(movies_6_clean,aes(x=factor(decade),fill = genres)) +
  geom_bar(position='dodge') +
  labs(
    title = "Ewolucja gatunków filmowych w czasie",
    x = "Dekada",
    y = "Liczba filmów",
  ) + 
  theme_minimal()

print("Wykres pokazuje, że współczesne kino to przede wszystkim ogromny wzrost liczby produkcji, który wystrzelił po 1990 roku. Największą popularnością cieszą się niezmiennie dramaty i komedie, ale w ostatnich dwóch dekadach dołączyły do nich filmy akcji, które stały się nowym filarem branży. Niższy słupek przy roku 2020 nie oznacza spadku zainteresowania, a jedynie fakt, że ta dekada jeszcze trwa.")

#7 Co z czym się wiąże? Macierz korelacji zmiennych numerycznych.

movies_7 = movies_data[movies_data$revenue>0 & movies_data$budget > 0 & movies_data$runtime > 0 & movies_data$popularity > 0 & movies_data$vote_average > 0& movies_data$vote_average > 0,]

numeric_cols = movies_7 %>% select(budget, revenue, runtime, vote_count, popularity)
corr_matrix = cor(numeric_cols,use='complete.obs') #complete obs ingnoruje braki analizuje tylko wiersze ktore maja wszystkie dane

ggcorrplot(corr_matrix,
           type='lower', # tylko dolna polowa
           lab = T, # wartosc korelacji do kwadratu
           colors = c('blue','white','red'),
           title = "Mapa korelacji parametrów filmowych",
           ggtheme = theme_minimal())
      

print("Analiza jasno pokazuje, że w świecie filmu pieniądze idą w parze z rozgłosem, ale niekoniecznie z jakością. Silna korelacja między budżetem a przychodami (0.72) potwierdza, że wysokie nakłady finansowe zazwyczaj gwarantują sukces komercyjny. Jednocześnie niemal zerowy związek między budżetem a ocenami (−0.01) oraz niska korelacja popularności z ocenami (0.09) dowodzą, że to, co jest drogie i modne, rzadko idzie w parze z najwyższym uznaniem widzów. Krótko mówiąc: budżet buduje zasięgi, ale nie buduje wysokich not u odbiorców.")

#8 Hipoteza: "Widzowie wyżej oceniają filmy długometrażowe ('epickie') niż filmy o standardowej długości."

movies_8 = movies_data %>%
  filter(!is.na(runtime), !is.na(vote_average)) %>%
  mutate(length_type = ifelse(runtime > 150, "Epicki (>150 min)", "Standardowy (<=150 min)"))

test_result = wilcox.test(vote_average ~ length_type, data = movies_8)
print(test_result)

print("Odrzucamy Hipoteze 0 czyli istnieje bardzo silny dowod statystczny ze oceny filmow zaleza od ich dlugosci.") 
print("Wniosek: Filmy długometrażowe są oceniane istotnie lepiej niż filmy standardowe.")

#9 Model Regresji Logistycznej sprawdzajacy ktora zmienna najbardziej wplywa na hitowosc filmu


movies_9 = movies_3 %>%
  mutate(
    czy_sukces = (ROI > median(ROI,na.rm=T) & vote_average > 7.0),
    is_hit = ifelse(czy_sukces == T,1,0)
  )
movies_9 = movies_9[movies_9$revenue>0 & movies_9$budget > 0 & movies_9$runtime > 0 & movies_9$popularity > 0 & movies_9$vote_average > 0& movies_9$vote_average > 0,]

model_hit = glm(is_hit ~ budget + runtime + vote_count + vote_average + popularity,
                 data=movies_9,
                 family=binomial
                 )

results = as.data.frame(summary(model_hit)$coefficients)
results$coef = rownames(results)
results = results[results$coef !="(Intercept)",]

ggplot(results,aes(x=reorder(coef,abs(`z value`)),y=abs(`z value`))) +
  geom_col(fill='steelblue') + 
  labs(
    title = "Co wpływa na sukces filmu?",
    x = "Cecha filmu",
    y = "Siła wpływu"
  ) +
  theme_minimal()

print("Analiza wykazała, że choć budżet silnie koreluje z przychodami, to ostateczny status hitu najskuteczniej definiują wysoka jakość artystyczna (ocena) oraz duże zaangażowanie społeczności (liczba głosów), a nie sam czas trwania filmu.")






