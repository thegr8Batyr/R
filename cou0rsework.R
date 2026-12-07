library(languageR)
library(tidyverse)

load(file=r"(C:\Users\Batyrkhan\OneDrive\Рабочий стол\Masters\R\l2rate.rda)")
#1. Extract summary statistics about the speaker demographics (age, sex, length of residence).

demographics <- l2rate %>%
  as_tibble()%>%
  select(speaker, age, sex, years_uk) %>%
  distinct()

summary(demographics)


#AGE
age_data <- summary(demographics$age)

#YEARS
years_data <- summary(demographics$years_uk)



#SEX: sex_data <- summary(demographics$sex) doesnt work, only counts
  #F
female_only <- demographics%>%
  filter(sex == "F")

female_count <- count(female_only)

  #M
male_only <- demographics%>%
  filter(sex == "M") 

male_count <- count(male_only)


  #TOTAL
total <- male_count + female_count

percentages <- c("male percentage =", (male_count/total)*100, "female percentage =", (female_count/total)*100) 

print(percentages)

#plotting fo rfun

ggplot (demographics,
        aes(x = age, y = years_uk, fill=sex))+
  geom_point()+
  geom_smooth(method = "lm")





#2. Extract descriptive statistics about articulation rate.

articulation <- summary(l2rate$artic_rate)
articulation

#is this enough?


#3. Visualise articulation rate, depending on length of residence and task.

#PLOTTING:
  #ARTIC ¬ YEARS
ggplot(l2rate,
  aes(y = artic_rate, x = years_uk, colour = task))+
  geom_point() +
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
copy <- l2rate
copy$task <- relevel(copy$task, ref = "PIC") 
years_task = lm(artic_rate ~ years_uk + task, data = copy)
summary(years_task)

#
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

fit1 <- lm( artic_rate ~ years_uk + task + years_uk*task, data = copy)

summary(fit1)
#years_uk           0.068655   0.007667   8.954 2.07e-15 ***
#taskREAD           0.901837   0.125154   7.206 3.42e-11 ***
#taskCONV           0.206027   0.125154   1.646  0.10200    
#years_uk:taskREAD -0.034053   0.010843  -3.141  0.00206 ** 
#years_uk:taskCONV  0.016496   0.010843   1.521  0.13047


#there is unreliable effect between residence and task, p values too high