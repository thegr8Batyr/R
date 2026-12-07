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

lengthfit <- lm(LengthOfRecipient ~ DefinOfRec + RealizationOfRecipient + RealizationOfRecipient*DefinOfRec, data = dataset)
