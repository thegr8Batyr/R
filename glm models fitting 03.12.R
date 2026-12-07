#03/12/2026 Stats R Class
library("languageR")
library("tidyverse")

full_dataset <- as_tibble(dative)

dataset <- full_dataset %>%
  as_tibble()%>%
  select(LengthOfRecipient, DefinOfRec, RealizationOfRecipient)
ggplot(dataset, 
  aes(x=DefinOfRec, y=LengthOfRecipient, fill=RealizationOfRecipient))+
  geom_boxplot()

#formula is length = b1 + b2*phrase + b3 * indef + b4*phrase*indef  

lengthfit <- lm(LengthOfRecipient ~ DefinOfRec + RealizationOfRecipient + RealizationOfRecipient*DefinOfRec, 
                data = dataset)

testfit <- lm(LengthOfRecipient ~ DefinOfRec * RealizationOfRecipient, 
              data = dataset) # same thing




full_dataset <- as_tibble(ratings)
dataset <- full_dataset %>%
  select(meanFamiliarity, Complex, SynsetCount)

ggplot(dataset, 
  aes(x=SynsetCount, y=meanFamiliarity, colour=Complex))+
  geom_smooth(method = "lm")

famsyn <- lm(meanFamiliarity ~ SynsetCount * Complex, data = (dataset))


#fam = 0.6099 + 2.7085 * synset + 2.461 * complex - 2.0776 * complex*synset
# default complex = simplex


dataset <- full_dataset %>%
  select(meanFamiliarity, Frequency, FamilySize)

freqfamfam <- lm(Frequency ~ meanFamiliarity * FamilySize, dataset)
summary(freqfamfam)

#freq = 2.438 + (0.42998 * familiarity) + (1.05171 * famsize) - (0.03054 * famsize * famity)
#y = 2.438 + (0.42998 * familiarity) + (1.05171 * famsize) - (0.03054 * famsize * famity)


ggplot(dataset, 
       aes(x=SynsetCount, y=meanFamiliarity))+
  geom_boxplot(method = "lm")



dataset <- as_tibble(dative)
df <- dataset %>%
  select(RealizationOfRecipient, LengthOfRecipient)

fit <- glm(RealizationOfRecipient ~ LengthOfRecipient,
           data = df,
           family = "binomial")
summary(fit)
exp(-2.341)
