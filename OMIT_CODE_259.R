ipak <- function (pkg) {
  new.pkg <- pkg[!(pkg %in% installed.packages()[, "Package"])]
  if (length(new.pkg)) 
    install.packages(new.pkg, dependencies = TRUE)
  sapply(pkg, require, character.only = TRUE)
}
packages <- c("afex", "vcd", "ggplot2", "likert", "lattice", "pbkrtest", "reshape2", "car", "plyr", "MASS", "lme4",
              "effects", "lmerTest", "multcomp", "lsmeans", "Hmisc", "tidyr", "ordinal","brms","jtools","DHARMa","rstanarm","plyr","BayesFactor",
              "magrittr","ggeffects","sjmisc","splines","ddply","tidyverse","bayestestR")
ipak(packages)
install.packages(packages)
setwd(dirname(rstudioapi::getActiveDocumentContext()$path))

####Trial 1###

#If starting from scratch: Do children think that people who disclose emotions are the better friend that people who disclose facts?
OMIT<-read.csv("OMIT_data_1.9.25.csv")

#this is where you change the data to 'long' format. This is to analyze 'BetterFriend'

#OMIT_Long_BetterFriend<-gather(OMIT, condition, answer, BetterFriend_sad, BetterFriend_happy)

#no need to make new columns for the two conditions



# Edit the CSV outside of R (select column, go to 'data', go to 'text to columns' then do 
#dilineated with an '_' rename the columns as condition_EF (for whether its emotion or fact) 
#and condition_HS (happy or sad) so that you have one column for whether its an emotion or a fact and one column for whether its happy or sad
OMIT_Long_BetterFriend<-read.csv("OMIT_Long_Betterfriend.csv")


#####BEST FRIEND ANALYSIS FOR TRIAL 1####
#Now we will analyze Best Friend to ask whether happy or sad made a difference. 

#1 is emoiton 0 is fact

#glm to investigate the effects of condition on children's answers

analysis<-glmer(answer~condition+(1|ID), family=binomial(link="logit"), OMIT_Long_BetterFriend)

summary(analysis)
confint(analysis)
exp(fixef(analysis))


#using a bayesian approach with the same model...


#full model
xfit1 <- brm (answer~condition + (1|ID), data = OMIT_Long_BetterFriend, family='bernoulli',save_all_pars = TRUE, iter= 3000, warmup= 1000, thin= 1,chains=4)

plot(rope(xfit1))

summary(xfit1)

    
     #Rope Method with package to test for effects of condition
     plot(rope(xfit1))
     
     rope(xfit1)
    
#######Trial 2############
     
###Food Sharing Emotions##
    
      #If starting from scratch for trial 2: Do children think that children are more likely to disclose sad emotions versus facts than happy emotions versus facts to close others?
    # OMIT<-read.csv("OMIT.csv")
     
    # OMIT_Long_sharing<-gather(OMIT, condition, answer,IceCream_sad,Candy_sad, IceCream_happy, Candy_happy)
     
     #write.csv(OMIT_Long_sharing,"OMIT_Long_sharing.csv")
    
      #in excel make two columns for item and emotion shared
     
     OMIT_Long_sharing<-read.csv("OMIT_Long_sharing.csv")
     
     
     OMIT_Long_sharing$ID<-factor(OMIT_Long_sharing$ID)
     OMIT_Long_sharing$Age<-factor(OMIT_Long_sharing$Age..Years.)
     OMIT_Long_sharing$item<-factor(OMIT_Long_sharing$item) # This is what type of item
     OMIT_Long_sharing$emotion<-factor(OMIT_Long_sharing$emotion) # This is what type of emotion
     
     #1 is emotion 0 is fact
     
     #glm to investigate the effects of condition on children's answers
     
     analysis<-glmer(answer~emotion+Age+(1|ID), family=binomial(link="logit"), data=OMIT_Long_sharing)
     
     summary(analysis)
     confint(analysis)
     exp(fixef(analysis))

     
     #using a bayesian approach with the same model...
     

     #full model
     xfit1 <- brm (answer~item + Age + (1|ID), data = OMIT_Long_sharing, family='bernoulli',save_all_pars = TRUE, iter= 3000, warmup= 1000, thin= 1,chains=4)
     
     plot(rope(xfit1)
    
   ########### Trial 3 #################  
          
     ####ParentSharing####
     #If starting from scratch for trial 3: Do children think that children are more likely to disclose sad emotions versus facts than happy emotions versus facts to close others?
     OMIT<-read.csv("OMIT.csv")
     
     OMIT_Long_mom<-gather(OMIT, condition, answer,Mom_sad,Mom_happy,Fmom_sad,Fmom_happy)
     
     write.csv(OMIT_Long_mom,"OMIT_Long_mom.csv")
     #in excel make two columns for item and emotion shared
     
     OMIT_Long_mom<-read.csv("OMIT_Long_mom.csv")
     
     
     OMIT_Long_mom$ID<-factor(OMIT_Long_mom$ID)
     OMIT_Long_mom$Age<-factor(OMIT_Long_mom$Age..Years.)
     OMIT_Long_mom$relationship<-factor(OMIT_Long_mom$relationship) # This is what type of item
     OMIT_Long_mom$emotion<-factor(OMIT_Long_mom$emotion) # This is what type of item
     
     #1 is emotion 0 is fact
     
     #glm to investigate the effects of condition on children's answers
     
     analysis<-glmer(answer~relationship*emotion+Age+(1|ID), family=binomial(link="logit"), data=OMIT_Long_mom)
     
     summary(analysis)
     confint(analysis)
     exp(fixef(analysis))
    
     
     #full model
     xfit1 <- brm (answer~relationship*emotion + Age + (1|ID), data = OMIT_Long_mom, family='bernoulli',save_all_pars = TRUE, iter= 3000, warmup= 1000, thin= 1,chains=4)
     
     plot(rope(xfit1))
     rope(xfit1)
     