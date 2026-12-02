install.packages("languageR")  # Only needed once
library(languageR)
data(ratings)
meanFam <- 0


model <- lm(meanFamiliarity ~ Frequency + SynsetCount,
            data = ratings)

summary(model)
#y = a + b*freq + b*synsetcount#
residuals <- sum(model$residuals **2)
freqslope <- model$coefficients
# 