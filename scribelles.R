library(languageR)
library(tidyverse)

fam <- ratings %>%
  as_tibble() %>%
  select(meanFamiliarity, Frequency, SynsetCount)
fam
plot(fam)
fit1 <- lm(Frequency ~ meanFamiliarity, data = fam)
fit2 <- lm(Frequency ~ SynsetCount, data = fam)
fit3 <- lm(Frequency ~ meanFamiliarity + SynsetCount, data = fam)

summary(fit1)
summary(fit2)
summary(fit3)

readers <- beginningReaders%>%
  as_tibble() %>%
  select(ProportionOfErrors, LogFamilySize, OrthLength, LogFrequency)
readers
 


summary (readers)
zFamsize <- scale(readers$LogFamilySize) 
zLen <- scale(readers$OrthLength)
zFreq <- scale(readers$LogFrequency)

fit10 <- lm(ProportionOfErrors ~ LogFamilySize + OrthLength + LogFrequency, data = readers) 
fit10
  