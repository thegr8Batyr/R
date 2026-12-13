library(languageR)
library(tidyverse)

load(file=r"(C:\Users\Batyrkhan\OneDrive\Рабочий стол\Masters\R\l2rate.rda)")
#1. Extract summary statistics about the speaker demographics (age, sex, length of residence).

demographics <- l2rate %>%
  as_tibble()%>%
  select(speaker, age, sex, years_uk) %>%
  distinct()

summary(demographics)

demographic_table <- tibble(
  Variable = c("age", "years_uk"),
  
  Mean = c(mean(demographics$age),
           mean(demographics$years_uk)),
  
  SD = c(sd(demographics$age),
         sd(demographics$years_uk)),
  
  Median = c(round(median(demographics$age), 3),
             round(median(demographics$years_uk), 3)),
  
  Min = c(min(demographics$age),
          min(demographics$years_uk)),
  
  Max = c(max(demographics$age),
          max(demographics$years_uk))
)
demographic_table<-demographic_table %>%
  select(Variable, Mean, Median, SD, Min, Max)

demographic_export<-demographic_table %>%  
  mutate(SD = round(demographic_table$SD, 3),
         Mean = round(demographic_table$Mean, 3))

demographic_export$Variable <- c("Age", "Length of Residence")
demographic_export
library(writexl)
write_csv(demographic_export, "C:/Users/Batyrkhan/OneDrive/Рабочий стол/Masters/R/demographicdata.csv")
#SEX: sex_data <- summary(demographics$sex) doesnt work, only counts
  #F
female_only <- demographics%>%
  filter(sex == "F")

female_count <- count(female_only)$n

  #M
male_only <- demographics%>%
  filter(sex == "M") 

male_count <- count(male_only)$n


  #TOTAL
total <- male_count + female_count

percentages <- 
  tibble("total" = total,
         "female n" = female_count,
         "male n" = male_count,
         "female percentage" =  round((female_count/total*100), 2),
         "male percentage" = round(male_count/total*100, 2)
          )          
percentages

#plotting fo rfun

ggplot (demographics,
        aes(x = age, y = years_uk, fill=sex))+
  geom_point()+
  geom_smooth(method = "lm")





#2. Extract descriptive statistics about articulation rate.

artic_stat <- l2rate %>%
  as_tibble()%>%
  select (speaker, artic_rate)

artic_stat <- tibble(
  Variable = c("artic_rate"),
  
  Mean = round(mean(l2rate$artic_rate), 3),
  
  Median = round(median(l2rate$artic_rate), 3),
           
  SD = round(sd(l2rate$artic_rate),3),

  Min = round(min(l2rate$artic_rate), 3),
  
  Max = round(max(l2rate$artic_rate), 3)
)
artic_stat
artic_stat$Variable <- c("Articulation Rate")
write_csv(artic_stat, "C:/Users/Batyrkhan/OneDrive/Рабочий стол/Masters/R/artic-table.csv")


#3. Visualise articulation rate, depending on length of residence and task.

#PLOTTING:
  #ARTIC ¬ YEARS
ggplot(l2rate,
  aes(y = artic_rate , x = years_uk, colour = task))+
  geom_point() +
  geom_smooth(method="lm")+
  labs(x = "Length of Residence", y ="Articulation Rate")



ggplot(l2rate,
      aes(y = artic_rate, x = years_uk))+
      geom_point()+
      geom_smooth(method="lm")


  #ARTIC ¬ AGE
ggplot(l2rate,
       aes(y = artic_rate, x = age, colour = task))+
  geom_point() +
  geom_smooth(method="lm")

  #ARTIC¬SEX
ggplot(l2rate,
       aes(y = artic_rate, x = sex, fill = task))+
  geom_boxplot()



#4. Build a regression model predicting articulation rate, depending on length of residence and task, both
  #as main predictors. Provide a model summary table. Which predictors affect articulation rate and how?
#build model where artic_rate = years + task?
#RELEVEL TO MAKE IT MORE READABLE
copy <- l2rate
copy$task <- relevel(copy$task, ref = "PIC")

#BUILD THE MODEL
reg.model = lm(artic_rate ~ years_uk + task, data = copy)
summary(reg.model)
reg.data <- summary(reg.model)$coefficients %>%
  as_tibble(rownames = "Predictor")
  
r_sq <- summary(reg.model)$r.squared
r_sq
reg.data$Predictor <- c("Intercept", "Length of Residence", "Task CONV", "Task READ")
reg.data$Estimate <- round(reg.data$Estimate, 3)
reg.data$`Std. Error` <- round(reg.data$`Std. Error`, 3)
reg.data$`t value` <- round(reg.data$`t value`, 3)
reg.data <- reg.data%>%
  add_row(
    Predictor = "R²",
    Estimate = round(r_sq, 3)
  )
reg.data <- reg.data %>%
  rename("p value" = `Pr(>|t|)`)
for (i in 1:nrow(reg.data)) {
  if (as.numeric(reg.data$`p value`[i]) <= 0.001) {reg.data$`p value`[i] = "<0.001"}
}
for (i in 1:nrow(reg.data)) {
  if (is.na(reg.data$`Std. Error`[i])) {reg.data$`Std. Error`[i] = "-"}
}
for (i in 1:nrow(reg.data)) {
  if (is.na(reg.data$`t value`[i])) {reg.data$`t value`[i] = "-"}
}
for (i in 1:nrow(reg.data)) {
  if (is.na(reg.data$`p value`[i])) {reg.data$`p value`[i] = "-"}
}
reg.data
write_csv(reg.data, "C:/Users/Batyrkhan/OneDrive/Рабочий стол/Masters/R/regr-model-table.csv")
#articrate = 3.619121 + years * 0.062803 + READ * 0.557833 + CONV * 0.372667 
#for each year of residence the artic rate goes up 0.062803
#READ tasks have artic rate 0.557833 higher than PIC
#CONV tasks have artic rate 0.372667 higher than PIC

#both tasks and years have p<0.001

#Multiple R-squared:  0.6431
#the model accounts for 64.31% of variance in artic rate

#5. Is the effect of length of residence on articulation rate consistent across different tasks? Modify your
  #previous model such that it includes an interaction between length of residence and task. Can you
  #confirm there is an interaction? If you think there is an interaction, retain it in the model and use this
  #model in steps 6 and 7. Otherwise, revert to the simpler model without an interaction.

interaction.model <- lm( artic_rate ~ years_uk + task + years_uk*task, data = copy)

summary(interaction.model)

int.data <- summary(interaction.model)$coefficients %>%
  as_tibble(rownames = "Predictor")

r_sq_int <- summary(interaction.model)$r.squared
r_sq_int

int.data$Predictor <- c("Intercept", "Length of Residence", "Task CONV", "Task READ", "LoR-CONV Interaction", "LoR-READ Interaction")
int.data$Estimate <- round(int.data$Estimate, 3)
int.data$`Std. Error` <- round(int.data$`Std. Error`, 3)
int.data$`t value` <- round(int.data$`t value`, 3)
int.data <- int.data%>%
  add_row(
    Predictor = "R²",
    Estimate = round(r_sq_int, 3)
  )
int.data <- int.data %>%
  rename("p value" = `Pr(>|t|)`)
for (i in 1:nrow(int.data)) {
  
  value <- suppressWarnings(as.numeric(int.data$`p value`[i]))
  
  if (!is.na(value)) {
    
    if (value < 0.001) {
      int.data$`p value`[i] <- "<0.001"
    } else {
      int.data$`p value`[i] <- round(value, 3)
    }
  }
}
for (i in 1:nrow(int.data)) {
  if (is.na(int.data$`Std. Error`[i])) {int.data$`Std. Error`[i] = "-"}
}
for (i in 1:nrow(int.data)) {
  if (is.na(int.data$`t value`[i])) {int.data$`t value`[i] = "-"}
}
for (i in 1:nrow(int.data)) {
  if (is.na(int.data$`p value`[i])) {int.data$`p value`[i] = "-"}
}
int.data
write_csv(int.data, "C:/Users/Batyrkhan/OneDrive/Рабочий стол/Masters/R/int-model-table.csv")
#                    Estimate    Std. Error t value   Pr(>|t|)    
#(Intercept)          3.559999   0.088497   40.227  < 2e-16 ***
#  years_uk           0.068655   0.007667   8.954     2.07e-15 ***
#  taskREAD           0.901837   0.125154   7.206     3.42e-11 ***
#  taskCONV           0.206027   0.125154   1.646     0.10200    
#years_uk:taskREAD   -0.034053   0.010843  -3.141     0.00206 ** 
#  years_uk:taskCONV  0.016496   0.010843   1.521     0.13047 

summary(reg.model)
#Coefficients:
#              Estimate   Std. Error t value   Pr(>|t|)    
#(Intercept)   3.619121   0.066305   54.583  < 2e-16 ***
#  years_uk    0.062803   0.004741   13.246  < 2e-16 ***
#  taskREAD    0.557833   0.064841   8.603     1.42e-14 ***
#  taskCONV    0.372667   0.064841   5.747     5.44e-08 ***

#there is unreliable effect between residence and task, p values too high


anova(reg.model, interaction.model)

#Model 1: artic_rate ~ years_uk + task
#Model 2: artic_rate ~ years_uk + task + years_uk * task
#Res.Df    RSS    Df   Sum of Sq   F       Pr(>F)    
#1    140 14.127                                  
#2    138 12.138  2    1.9884    11.303   2.845e-05 ***
  
  


qqnorm(resid(interaction.model),
       main = "Normal Q-Q plot of residuals",
       xlab = "Theoretical quantiles",
       ylab = "Residual quantiles")

qqline(resid(interaction.model))

plot(fitted(interaction.model),
     resid(interaction.model),
     xlab = "Fitted values",
     ylab = "Residuals")


plot(fitted(interaction.model),resid(interaction.model))

#assumptions not rly met



library(car)

vif.int <- car::vif(interaction.model)

vif.table <- vif.int %>%
  as_tibble(rownames = "Term") %>%
  mutate(Term = c("LoR", "TT", "LoR-TT")) %>%
  rename("Adjusted GVIF" = "GVIF^(1/(2*Df))") %>%
  mutate(across(where(is.numeric), ~ round(.x, 3)))

vif.table
write_csv(vif.table, "C:/Users/Batyrkhan/OneDrive/Рабочий стол/Masters/R/VIF-int.csv")

vif.reg <- car::vif(reg.model)
vif.table.reg <- vif.reg %>%
  as_tibble(rownames = "Term") %>%
  mutate(Term = c("LoR", "TT")) %>%
  rename("Adjusted GVIF" = "GVIF^(1/(2*Df))") %>%
  mutate(across(where(is.numeric), ~ round(.x, 3)))

vif.table.reg
vif.reg
write_csv(vif.table.reg, "C:/Users/Batyrkhan/OneDrive/Рабочий стол/Masters/R/VIF-reg.csv")

#Provide a conclusion that addresses the main research question: How does articulation rate vary
#depending on length of residence and task?


citation()
citation("car")
citation("tidyverse")
citation("ggplot2")
