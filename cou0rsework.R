library(languageR)
library(tidyverse)

dataset <- l2rate %>%
  as_tibble() %>%
  select(age, task, years_uk, artic_rate)

plot(dataset)
fit1 <- lm( artic_rate ~ years_uk, age, data = dataset)

summary(fit1)

#need to turn sex = f or m to sex = 1 or 0
#also task should be a factor 