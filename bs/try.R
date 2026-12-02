install.packages ("tidyverse")
library(tidyverse)
install.packages ("Rtool")

install.packages("languageR")
library(languageR)

load ("C:/Users/Batyrkhan/Downloads/lexdec.Rda")

summary(lexdec)
lexdec %>% 
  filter(Word == 'almond')

lexdec %>%
  filter(Word == 'almond') %>%
  summarise(mean(RT))

cateng<- lexdec %>%
  filter(Word == 'cat' & NativeLanguage == 'English')

summary(cateng)
catOwlEng <- lexdec %>%
  filter (Word == 'cat' | Word == 'owl' & NativeLanguage == 'English')


lexdec.sorted <- lexdec %>%
  arrange(Frequency)

hist(lexdec$Frequency)
plot(density (lexdec$Frequency))

lexdec %>%
  ggplot ()+
  aes(Frequency, colour=(Class), linetype = (Class))+
  geom_density()

lexdec %>%
  ggplot ()+
  aes(x=Class,y= RT)+
  geom_boxplot()

lexdec %>%
  ggplot()+
  aes(Correct, fill=Class)+
  geom_bar(position='dodge')

lexdec%>%
  group_by(Correct, Class)%>%
  summarise(n())


summary(cateng)
lexdec %>%
  ggplot ()+
  aes(Frequency, RT)+
  geom_point()+
  stat_smooth(method='lm')

