# HW 14 
# Jaden Nguyen

library(tidyverse)
library(lmtest)
library(AICcmodavg)

#### Objective 1 ####

## Code from Lucas ##

# Congrats, you are in charge of a fish hatchery.  You have  phenotypes of true-
# breeding brook trout.  Your fishermen want trout stocked that are easier to 
# catch, because they suck.  Besides there are stupid naming conventions that
# are usual for strains of trout, you refer to them as snub-nose and round-nose
# trout.  Find the hungrier trout (those that have a higher feeding rate)

#Do brook trout vary in feeding rate based on the length of their mouth?

TroutFeeding <- read.csv("trout_feeding.csv")

ggplot(data = TroutFeeding, aes(x = Mouth_Length, y = Feed_Rate, color = Mouth_Type)) + geom_point()

Mod1 <- lm(Feed_Rate ~ Mouth_Length * Mouth_Type, data = TroutFeeding) # full model & interaction term
Mod2 <- lm(Feed_Rate ~ Mouth_Length + Mouth_Type, data = TroutFeeding)
Mod3 <- lm(Feed_Rate ~ Mouth_Type, data = TroutFeeding) # reduced model, no interaction term

summary(Mod1) # not significant 
summary(Mod2) # no significant influence for mouth length, significant relationship by mouth type
summary(Mod3) # significant difference in feeding rates by mouth type 

ggplot(data = TroutFeeding, aes(x = Mouth_Length, y = Feed_Rate, color = Mouth_Type)) + geom_point() + geom_smooth(method = "lm")

# There is significant difference in feeding rate for mouth types, with no significant influence from mouth length. This means that the snub-nose trout are hungrier, and therefore should be easier to catch. Managers should be stocking more snub-nosed trout to appease the angry fishermen. 


Mod1_ll <- logLik(Mod1)
Mod3_ll <- logLik(Mod3)

# neg log likelihood values are the same between the two models

lrtest(Mod1, Mod3)

# the interaction term for mouth length has no influence, so the parameter should not be included. in this case, the simpler model is preferable! this is the same result as was found before.


#### Objective 2 ####

# make all the models to compare
Mod_full <- lm(Feed_Rate ~ Mouth_Length * Mouth_Type, data = TroutFeeding) # full model, both X vars & interaction term
Mod_main <- lm(Feed_Rate ~ Mouth_Length + Mouth_Type, data = TroutFeeding) # no interaction term
Mod_Mouth_Type <- lm(Feed_Rate ~ Mouth_Type, data = TroutFeeding) 
Mod_Mouth_Lenght <- lm(Feed_Rate ~ Mouth_Length, data = TroutFeeding)
Mod_intercept <- lm(Feed_Rate ~ 1, data = TroutFeeding)

Mods_list<-list()
Mods_list[[1]] <- Mod_full
Mods_list[[2]] <- Mod_main
Mods_list[[3]] <- Mod_Mouth_Type
Mods_list[[4]] <- Mod_Mouth_Lenght
Mods_list[[5]] <- Mod_intercept

names(Mods_list) <- c("Mod_full", "Mod_main", "Mod_Mouth_Type",
                      "Mod_Mouth_Lenght", "Mod_intercept")

AICtable <- aictab(cand.set = Mods_list, sort = TRUE)

AICtable

# the best model (mouth type, no interaction term) had the lowest AICc value. No other models had a delta_AICc value less than 2, although the "main" model (including both X variables but no interaction term) had a delta_AICc value of 2.05. Ecologically, this means that the feed rate is only significantly different based on mouth type, not mouth length. 
