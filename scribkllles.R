dataset1 <- as_tibble(dative)
dataset1

dataset0 <- dataset1 %>%
  as_tibble() %>%
  select(LengthOfRecipient, RealizationOfRecipient)
dataset0

dataset0 %>%
  ggplot()+
  aes(x = RealizationOfRecipient, y = LengthOfRecipient) +
  geom_boxplot()

fit <- lm(LengthOfRecipient ~ RealizationOfRecipient, dataset0) #it takes NP as reference
summary(fit)

semantic <- dataset1 %>%
  as_tibble() %>%
  select(LengthOfRecipient, SemanticClass)
semantic

semantic %>%
  ggplot()+
  aes(y = LengthOfRecipient, x = SemanticClass) +
  geom_boxplot()

fit1 <- lm(LengthOfRecipient ~ SemanticClass, semantic)

semantic1.1 <- semantic %>%
  mutate(SemanticClass = relevel(SemanticClass, ref = "f"))

fit1.1 <- lm(LengthOfRecipient ~ SemanticClass, semantic1.1)
fit1.1

semantic1.1 %>%
  ggplot()+
  aes(y = LengthOfRecipient, x = SemanticClass) +
  geom_boxplot()

lastdata <- dataset1 %>%
  as_tibble() %>%
  select(LengthOfTheme, SemanticClass, LengthOfRecipient)
lastdata

fitlast <- lm(LengthOfRecipient ~ LengthOfTheme + SemanticClass, lastdata)
fitlast
