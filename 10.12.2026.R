library(tidyverse)
library(lme4)
theme_set(theme_bw())
load(file='vowels.Rda')
summary(vowels)

vowels %>%
  ggplot()+
  aes(V1, duration)+
  geom_boxplot()

vowels %>%
  ggplot()+
  aes(stress, duration)+
  geom_boxplot()


dur.lm = lm(duration ~ stress +V1, data=vowels)

summary(dur.lm)


library(lme4)

dur.lmer = lmer(duration ~ (1|speaker) + (1|item) + stress + V1, data=vowels)

summary(dur.lmer)

dur.lmer2 = lmer(duration ~ (1+stress|speaker) + (1|item) +  stress + V1, data=vowels)

summary(dur.lmer2)

install.packages("emmeans")
library(emmeans)

emmeans(dur.lmer2, pairwise ~ stress)$contrasts


emmeans(dur.lmer2, pairwise ~ stress)$contrasts

qqnorm(resid(dur.lmer2))
qqline(resid(dur.lmer2))




vowels %>%
  ggplot()+
  aes(stress, duration)+
  geom_boxplot()
vowels %>%
  ggplot()+
  aes(V1, duration)+
  geom_boxplot()

dur.lm <- lm(duration ~ stress + V1, data = vowels)

summary(dur.lm)

library(lme4)

dur.lmer <- lmer(duration ~ (1| speaker) + (1|item)+ V1 + stress, data = vowels)
summary(dur.lmer)

summary(dur.lm)

vowels%>%
  ggplot()+
  aes(speaker, duration, fill = stress)+
  geom_boxplot()


dur.lmer2 <- lmer(duration ~ (1+ stress| speaker) + (1|item)+ V1 + stress, data = vowels)
summary(dur.lmer2)

library(emmeans)
emmeans(dur.lmer2, pairwise ~ stress)$contrasts
summary(huh)


dur.lmer3 <- lmer(duration ~ (1+ stress| speaker) + (1|item)+ V1 + stress, data = vowels)
summary(dur.lmer3)


qqnorm(resid(dur.lmer2))
qqline(resid(dur.lmer2))

plot(fitted(dur.lmer2),resid(dur.lmer2))

glottal_model <- lm(rate ~ age + gender, data = glottal)
plot(fitted(glottal_model),resid(glottal_model))



install.packages("effects")
library(effects)
plot(allEffects(dur.lmer2))


s.pred <- as.data.frame(effect("stress", dur.lmer2))
s.pred%>%
  ggplot()+
  aes(stress, fit)+
  geom_point()+
  geom_errorbar(aes(min = lower, max = upper))
