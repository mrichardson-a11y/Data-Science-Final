ipak <- function (pkg) {
  new.pkg <- pkg[!(pkg %in% installed.packages()[, "Package"])]
  if (length(new.pkg)) 
    install.packages(new.pkg, dependencies = TRUE)
  sapply(pkg, require, character.only = TRUE)
}
packages <- c("afex", "vcd", "ggplot2", "likert", "lattice", "pbkrtest", "reshape2", "car", "plyr", "MASS", "lme4",
              "effects", "lmerTest", "multcomp", "lsmeans", "Hmisc", "tidyr", "ordinal","brms","jtools","DHARMa","rstanarm","plyr","BayesFactor",
              "magrittr","ggeffects","sjmisc","splines","ddply","tidyverse","bayestestR", "janitor", "sjPlot")
ipak(packages)
install.packages(packages)

setwd(dirname(rstudioapi::getActiveDocumentContext()$path)) #relative path

##In put child and adult data
children_1<-read.csv("OMIT_data_1.9.25.csv") %>%
  clean_names()#First set of studies with children
adults_1 <- read.csv("OMIT-ADULT.csv") %>% 
  clean_names() #First set of studies with adults


# adding children and adults to a single list for data checks
participants <- list(
  children_1 = children_1,
  adults_1 = adults_1
)

# These are the expected number of participants for each dataset in the order that they are listed
thresholds <- c(57,47)

#This is a check to see if each dataset has the right number of participants
for (i in seq_along(participants)) {
  current_df <- participants[[i]]
  current_name <- names(participants)[i]
  limit <- thresholds[i]
  
  if (any(current_df$n != limit)) {
    print(paste(current_name, ": WARNING not the right amount of participants (limit is", limit, ")"))
  } else {
    print(paste(current_name, ": You're all good!"))
  }
}

glimpse(participants) # checking to see if they are all in snake case

## Transforming all trials to long format before analysis
trials <- list(
  better_friend  = "better|bf",
  food_sharing   = c("candy", "cream"),
  parent_sharing = c("mom", "friend")
)

# preventing overlap in columns
all_long <- imap(trials, \(pattern, trial_name) {
  participants %>%
    map(~ pivot_longer(.x,
                       cols = matches(pattern) & !contains("why") &
                         !(if (trial_name == "parent_sharing")
                           matches("better|bf|^mom_and_child$|^friends$")
                           else matches("^$")), 
                       names_to = "item", values_to = "answer",
                       values_transform = as.numeric)) %>%
    list_rbind(names_to = "dataset")
}) %>%
  list_rbind(names_to = "trial")


## EDA ###
ggplot(all_long, aes(x = answer)) +
  geom_histogram(binwidth = 1, fill = "orchid3", color = "white") +
  facet_grid(trial ~ dataset,
             labeller = labeller(
               dataset = c(children_1 = "Children", adults_1 = "Adults"),
               trial   = c(better_friend  = "Better friend",
                           food_sharing   = "Food sharing",
                           parent_sharing = "Parent sharing"))) +
  labs(x = "Rating", y = "Count") +
  theme_minimal()



#####ANALYSIS FOR ALL TRIALS####
#Trial 1: Do children and adults think that people who disclose emotions are the better friend that people who disclose facts?
#Trial 2: D children and adults think that people do disclose emotions over facts are willing to share a single ice cream cone over pieces of candy?
#Trial 3: Do children and adults think that children are more likely to disclose sad emotions versus facts more than happy emotions versus facts to close others?


#1 is emotion 0 is fact

#function that runs a glm to investigate the effects of condition on children and adult's answers

run_model <- function(df, formula = answer ~ item, family = binomial()) {
  fit <- glm(formula, data = df, family = family)
  list(model = fit, summary = summary(fit))
}
# splitting the data frame so that map treats each mini data frame as an element
results <- all_long %>%
  split(~ dataset + trial, drop = TRUE) %>%
  map(run_model)

map(results, "summary")



#using a bayesian approach with the same model...


#full model
run_model_bayes <- function(df, formula = answer ~ item, family = bernoulli()) {
  fit <- brm(formula, data = df, family = family)
  list(model = fit, summary = summary(fit))
}

results_bayes <- all_long %>%
  split(~ dataset + trial, drop = TRUE) %>%
  map(run_model_bayes)

results_bayes ## the bayseian model didn't run, so I'll stick with the glm for this assignment
 
 

## AI transparency: Claude was used to clarify error messages and fix syntax   