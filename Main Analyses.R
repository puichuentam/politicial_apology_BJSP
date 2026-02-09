#### Library ####

library(cjoint)
library(dplyr)
library(cregg)

if (!require("writexl")) install.packages("writexl")
library(writexl)

if (!require("patchwork")) install.packages("patchwork")
library(patchwork)

#### Overall Data frame Preparation ####

JP <- read.csv("JP_9_Feb.csv", header = T)
KOR <- read.csv("KOR_9_Feb.csv", header = T)

## Remove first two rows of header for filtering ##

JPClean <- JP[-c(1, 2),]
KORClean <- KOR[-c(1, 2),] 

## Functions ##

f2 <- selected ~ 
          Actor_of_apology +
          Perpetrator +
          Recipient_of_apology +
          Expression_of_remorse +
          Responsibility +
          Admitting_injustice +
          Acknowledging_victims +
          Repair +
          Common_ground +
          Future 

#### CREGG JP Apology Accept ####

ApologyAcceptJ <- read.qualtrics("JP_9_Feb.csv",
                                          responses = c("Apo_Conjoint1and2",
                                                        "Apo_Conjoint3and4",
                                                        "Apo_Conjoint5and6",
                                                        "Apo_Conjoint7and8",
                                                        "Apo_Conjoint9and10"),
                                          respondentID = "ResponseId",
                                          letter = "A",
                                          new.format = TRUE,
                                          ranks = c("Apo1_accept",
                                                    "Apo2_accept",
                                                    "Apo3_accept",
                                                    "Apo4_accept",
                                                    "Apo5_accept",
                                                    "Apo6_accept",
                                                    "Apo7_accept",
                                                    "Apo8_accept",
                                                    "Apo9_accept",
                                                    "Apo10_accept"))

ApologyAcceptJP <- rename(ApologyAcceptJ, 
                       Actor_of_apology = Who.apologizes,
                       Perpetrator = For.past.actions.by,
                       Recipient_of_apology = To.whom,
                       Expression_of_remorse = Saying,
                       Responsibility = Stating,
                       Admitting_injustice = Admitting,
                       Acknowledging_victims = Recognizing,
                       Repair = Offering, 
                       Common_ground = Acknowledging.that.Japan.and.Korea,
                       Future = Promising)

## Relabeling levels ##

levels(ApologyAcceptJP$Common_ground) <- list("Close neighbors" = "are close neighbours", 
                                           "Mutual understanding" = "promote mutual understanding", 
                                           "Common history" = "share common history")

levels(ApologyAcceptJP$Perpetrator) <- list("Japanese people" = "Japanese people  ",
                                         "Japanese war criminals"  =  "Japanese war criminals", 
                                         "Wartime Japanese government" = "Wartime Japanese government ",
                                         "Wartime Japanese military" = "Wartime Japans military ")

levels(ApologyAcceptJP$Repair)  <- list("Financial compensation" = "financial compensation",
                                     "Historical investigation" = "historical investigation")

levels(ApologyAcceptJP$Responsibility) <- list ("Japan's awareness of past actions" =
                                                  "Japans awareness of past actions",
                                             "Japan's past actions are irrefutable facts" =
                                               "Japans past actions are irrefutable facts",
                                             "Japan's responsibility for past actions" =
                                               "Japans responsibility for past actions ")

levels(ApologyAcceptJP$Expression_of_remorse) <- list ("We apologize"  = "We apologize",
                                                    "We are remorseful" = "We are remorseful",    
                                                    "We express condolences" = "We express condolences",
                                                    "We regret" = "We regret")

levels(ApologyAcceptJP$Future) <- list ("This will never happen again" = "That this will never happen again", 
                                     "Working together" = "Working together")

#### CREGG Korea Apology Accept ####

ApologyAcceptK <- read.qualtrics("KOR_9_Feb.csv",
                                 responses = c("Apo_Conjoint1and2",
                                               "Apo_Conjoint3and4",
                                               "Apo_Conjoint5and6",
                                               "Apo_Conjoint7and8",
                                               "Apo_Conjoint9and10"),
                                 respondentID = "ResponseId",
                                 letter = "A",
                                 new.format = TRUE,
                                 ranks = c("Apo1_accept",
                                           "Apo2_accept",
                                           "Apo3_accept",
                                           "Apo4_accept",
                                           "Apo5_accept",
                                           "Apo6_accept",
                                           "Apo7_accept",
                                           "Apo8_accept",
                                           "Apo9_accept",
                                           "Apo10_accept"))

ApologyAcceptKOR <- rename(ApologyAcceptK, 
                           Actor_of_apology = Who.apologizes,
                           Perpetrator = For.past.actions.by,
                           Recipient_of_apology = To.whom,
                           Expression_of_remorse = Saying,
                           Responsibility = Stating,
                           Admitting_injustice = Admitting,
                           Acknowledging_victims = Recognizing,
                           Repair = Offering, 
                           Common_ground = Acknowledging.that.Japan.and.Korea,
                           Future = Promising)

## Relabeling levels ##

levels(ApologyAcceptKOR$Common_ground) <- list("Close neighbors" = "are close neighbours", 
                                               "Mutual understanding" = "promote mutual understanding", 
                                               "Common history" = "share common history")

levels(ApologyAcceptKOR$Perpetrator) <- list("Japanese people" = "Japanese people ",
                                             "Japanese war criminals"  =  "Japanese war criminals", 
                                             "Wartime Japanese government" = "Wartime Japanese government ",
                                             "Wartime Japanese military" = "Wartime Japans military ")

levels(ApologyAcceptKOR$Repair)  <- list("Financial compensation" = "financial compensation ",
                                         "Historical investigation" = "historical investigation")

levels(ApologyAcceptKOR$Responsibility) <- list ("Japan's awareness of past actions" =
                                                   "Japans awareness of past actions",
                                                 "Japan's past actions are irrefutable facts" =
                                                   "Japans past actions are irrefutable facts",
                                                 "Japan's responsibility for past actions" =
                                                   "Japans responsibility for past actions ")

levels(ApologyAcceptKOR$Expression_of_remorse) <- list ("We apologize"  = "We apologize",
                                                        "We are remorseful" = "We are remorseful",    
                                                        "We express condolences" = "We express condolences",
                                                        "We regret" = "We regret ")

levels(ApologyAcceptKOR$Future) <- list ("This will never happen again" = "That this will never happen again", 
                                         "Working together" ="Working together")

levels(ApologyAcceptKOR$Recipient_of_apology) <- list ("All Korean victims" = " All Korean victims",  
                                                       "All people in Asia" = "All people in Asia",  
                                                       "Korean comfort women" = "Korean comfort women",
                                                       "Korean people" = "Korean people")

#### Fig. 1 Plot JP KOR AMCE Comparison ####

x <- cj(na.omit(ApologyAcceptJP), f2, id = ~Response.ID, estimate = "amce")
y <- cj(na.omit(ApologyAcceptKOR), f2, id = ~Response.ID, estimate = "amce")

x <- x %>%
  mutate(
    Country = "Japan")
x$Country <- as.factor(x$Country)

y <- y %>%
  mutate(
    Country = "Korea")
y$Country <- as.factor(y$Country)

z <- rbind(x,y)
z$Country <- as.factor(z$Country)

z <- z %>%
  mutate(
    BY = Country)

plot(z, vline = 0) + ggplot2::facet_wrap(~BY, ncol = 2L)


#### Fig. 2 Perception Data Frame Preparation ####

## JP Apology Accept Perception of Korean ##

JPClean$WarmCold <- as.numeric(JPClean$WarmCold)
WarmCold <- JPClean$WarmCold
mean(WarmCold)
# Koreans [1] 33.8255

ApologyAcceptJP$Koreansperceptiontionsplit <- WarmCold
ApologyAcceptJP <- ApologyAcceptJP %>%
  mutate(PerceptionFactor = case_when(Koreansperceptiontionsplit <= 33 ~ "Cold/Negative",
                                      Koreansperceptiontionsplit > 33 ~ "Warm/Positive"))
ApologyAcceptJP$PerceptionFactor <- as.factor(ApologyAcceptJP$PerceptionFactor)

## Check the number of rows 
length(which(ApologyAcceptJP$PerceptionFactor == "Cold/Negative"))
length(which(ApologyAcceptJP$PerceptionFactor == "Warm/Positive"))

## KOR Apology Accept Perception of Japanese ##
KORClean$WarmCold <- as.numeric(KORClean$WarmCold)
WarmColdKOR <- KORClean$WarmCold
mean(WarmColdKOR)
# Japanese [1] 32.52316

ApologyAcceptKOR$Japaneseperceptiontionsplit <- WarmColdKOR
ApologyAcceptKOR <- ApologyAcceptKOR %>%
  mutate(PerceptionFactor = case_when(Japaneseperceptiontionsplit <= 32 ~ "Cold/Negative",
                                      Japaneseperceptiontionsplit > 32 ~ "Warm/Positive" ))
ApologyAcceptKOR$PerceptionFactor <- as.factor(ApologyAcceptKOR$PerceptionFactor)

## Check the number of rows 
length(which(ApologyAcceptKOR$PerceptionFactor == "Cold/Negative"))
length(which(ApologyAcceptKOR$PerceptionFactor == "Warm/Positive"))

#### Fig. 2 Plot ####

x <- cj(na.omit(ApologyAcceptJP), f2, id = ~Response.ID, estimate = "mm", by = ~PerceptionFactor)
y <- cj(na.omit(ApologyAcceptKOR), f2, id = ~Response.ID, estimate = "mm", by = ~PerceptionFactor)

x <- x %>%
  mutate(
    Country = "Japan")
x$Country <- as.factor(x$Country)

y <- y %>%
  mutate(
    Country = "Korea")
y$Country <- as.factor(y$Country)

z <- rbind(x,y)
z$Country <- as.factor(z$Country)

plot(z, group = "Country") + ggplot2::facet_wrap(~BY, ncol = 2L)

# F test
cj_anova(ApologyAcceptJP, f2, id = ~Response.ID, by = ~PerceptionFactor)
cj_anova(ApologyAcceptKOR, f2, id = ~Response.ID, by = ~PerceptionFactor)

#### Fig. 3 Threat Data Frame Preparation ####

## JP Apology Accept Threat ##
JPClean$Japan_Today <- as.numeric(JPClean$Japan_Today)
Japan_Today <- JPClean$Japan_Today
mean(Japan_Today)

# [1] 3.20867

ApologyAcceptJP$threatsplit <- Japan_Today
ApologyAcceptJP <- ApologyAcceptJP %>%
  mutate(ThreatFactor = case_when(threatsplit < 4 ~ "Low Threat",
                                  threatsplit >= 4 ~ "High Threat"))
ApologyAcceptJP$ThreatFactor <- as.factor(ApologyAcceptJP$ThreatFactor)

## Check number of rows
length(which(ApologyAcceptJP$ThreatFactor == "Low Threat"))
length(which(ApologyAcceptJP$ThreatFactor == "High Threat"))

## KOR Apology Accept Threat ## 
KORClean$Japan.Today <- as.numeric(KORClean$Japan.Today)
Japan.Today <- KORClean$Japan.Today
mean(Japan.Today)

# [1] 4.616794

ApologyAcceptKOR$threatsplit <- Japan.Today
ApologyAcceptKOR <- ApologyAcceptKOR %>%
  mutate(ThreatFactor = case_when(threatsplit <= 4 ~ "Low Threat",
                                  threatsplit > 4 ~ "High Threat"))
ApologyAcceptKOR$ThreatFactor <- as.factor(ApologyAcceptKOR$ThreatFactor)

## Check number of rows
length(which(ApologyAcceptKOR$ThreatFactor == "Low Threat"))
length(which(ApologyAcceptKOR$ThreatFactor == "High Threat"))

#### Fig. 3 Plot ####

x <- cj(na.omit(ApologyAcceptJP), f2, id = ~Response.ID, estimate = "mm", by = ~ThreatFactor)
y <- cj(na.omit(ApologyAcceptKOR), f2, id = ~Response.ID, estimate = "mm", by = ~ThreatFactor)

x <- x %>%
  mutate(
    Country = "Japan")
x$Country <- as.factor(x$Country)

y <- y %>%
  mutate(
    Country = "Korea")
y$Country <- as.factor(y$Country)

z <- rbind(x,y)
z$Country <- as.factor(z$Country)

Test <- z %>%
  mutate(
    BY = Country)

Test$ThreatFactor <- factor(Test$ThreatFactor, levels = c("Low Threat", "High Threat"))
plot(Test, group = "ThreatFactor", vline=5, xlim = c(3,7)) + ggplot2::facet_wrap(~BY, ncol = 2L)

# F test
cj_anova(ApologyAcceptJP, f2, id = ~Response.ID, by = ~ThreatFactor)
cj_anova(ApologyAcceptKOR, f2, id = ~Response.ID, by = ~ThreatFactor)

#### Fig. 4 Ideology Data Frame Preparation ####

## JP Apology Accept Ideology ##
JPClean$Ideology <- as.numeric(JPClean$Ideology)
Ideology <- JPClean$Ideology
mean(Ideology)
#[1] 4.922483

ApologyAcceptJP$Ideology <- Ideology
ApologyAcceptJP <- ApologyAcceptJP %>%
  mutate(IdeologyFactor = case_when(Ideology < 5 ~ "Left",
                                    Ideology >= 5 ~ "Right"))
ApologyAcceptJP$IdeologyFactor <- as.factor(ApologyAcceptJP$IdeologyFactor)

## Check the number of rows 
length(which(ApologyAcceptJP$IdeologyFactor == "Left"))
length(which(ApologyAcceptJP$IdeologyFactor == "Right"))

## KOR Apology Accept Left-Right ##
KORClean$Ideology <- as.numeric(KORClean$Ideology)
Ideology <- KORClean$Ideology
mean(Ideology)
#[1] 4.95968

ApologyAcceptKOR$Ideology <- Ideology
ApologyAcceptKOR <- ApologyAcceptKOR %>%
  mutate(IdeologyFactor = case_when(Ideology < 5 ~ "Left",
                                    Ideology >= 5 ~ "Right"))
ApologyAcceptKOR$IdeologyFactor <- as.factor(ApologyAcceptKOR$IdeologyFactor)

## Check the number of rows 
length(which(ApologyAcceptKOR$IdeologyFactor == "Left"))
length(which(ApologyAcceptKOR$IdeologyFactor == "Right"))

#### Fig. 4 Plot ####

x <- cj(na.omit(ApologyAcceptJP), f2, id = ~Response.ID, estimate = "mm", by = ~IdeologyFactor)
y <- cj(na.omit(ApologyAcceptKOR), f2, id = ~Response.ID, estimate = "mm", by = ~IdeologyFactor)

x <- x %>%
  mutate(
    Country = "Japan")
x$Country <- as.factor(x$Country)

y <- y %>%
  mutate(
    Country = "Korea")
y$Country <- as.factor(y$Country)

z <- rbind(x,y)
z$Country <- as.factor(z$Country)

Test <- z %>%
  mutate(
    BY = Country)

Test$IdeologyFactor <- factor(Test$IdeologyFactor, levels = c("Left", "Right"))
plot(Test, group = "IdeologyFactor", vline=5, xlim = c(4,6)) + ggplot2::facet_wrap(~BY, ncol = 2L)

# F test
cj_anova(ApologyAcceptJP, f2, id = ~Response.ID, by = ~IdeologyFactor)
cj_anova(ApologyAcceptKOR, f2, id = ~Response.ID, by = ~IdeologyFactor)


#### Fig. 5 National ID Data Frame Preparation ####

## JP Apology Accept National ID ##

JPClean$Identification_1 <- as.numeric(JPClean$Identification_1)
JPClean$Identification_2 <- as.numeric(JPClean$Identification_2)
JPClean$Identification_3 <- as.numeric(JPClean$Identification_3)
JPClean$Identification_4 <- as.numeric(JPClean$Identification_4)

Identification_1 <- JPClean$Identification_1
Identification_2 <- JPClean$Identification_2
Identification_3 <- JPClean$Identification_3
Identification_4 <- JPClean$Identification_4


JPIdentification <- ((Identification_1 +
                        Identification_2 +
                        Identification_3 +
                        Identification_4)/4)

mean(JPIdentification)
#mean=5.659074

JPClean <- JPClean %>%
  mutate(JPIdentification = (Identification_1 +
                               Identification_2 +
                               Identification_3 +
                               Identification_4)/4)
ApologyAcceptJP$identificationsplit <- JPIdentification
ApologyAcceptJP <- ApologyAcceptJP %>%
  mutate(IdentificationFactor = case_when(identificationsplit < 5.65 ~ "Low ID",
                                          identificationsplit > 5.65 ~ "High ID"))
ApologyAcceptJP$IdentificationFactor <- as.factor(ApologyAcceptJP$IdentificationFactor)

## Check the number of rows 
length(which(ApologyAcceptJP$IdentificationFactor == "Low ID"))
length(which(ApologyAcceptJP$IdentificationFactor == "High ID"))

## KOR Apology Accept identification ##

KORClean$Identification_1 <- as.numeric(KORClean$Identification_1)
KORClean$Identification_2 <- as.numeric(KORClean$Identification_2)
KORClean$Identification_3 <- as.numeric(KORClean$Identification_3)
KORClean$Identification_4 <- as.numeric(KORClean$Identification_4)

Identification_1 <- KORClean$Identification_1
Identification_2 <- KORClean$Identification_2
Identification_3 <- KORClean$Identification_3
Identification_4 <- KORClean$Identification_4


KORIdentification <- ((Identification_1 +
                         Identification_2 +
                         Identification_3 +
                         Identification_4)/4)

mean(KORIdentification)
#[1] 5.507581

KORClean <- KORClean %>%
  mutate(KORIdentification = (Identification_1 +
                                Identification_2 +
                                Identification_3 +
                                Identification_4)/4)

ApologyAcceptKOR$identificationsplit <- KORIdentification
ApologyAcceptKOR <- ApologyAcceptKOR %>%
  mutate(IdentificationFactor = case_when(identificationsplit < 5.51 ~ "Low ID",
                                          identificationsplit > 5.51 ~ "High ID"))
ApologyAcceptKOR$IdentificationFactor <- as.factor(ApologyAcceptKOR$IdentificationFactor)

## Check the number of rows 
length(which(ApologyAcceptKOR$IdentificationFactor == "Low ID"))
length(which(ApologyAcceptKOR$IdentificationFactor == "High ID"))

#### Fig. 5 Plot ####

x <- cj(na.omit(ApologyAcceptJP), f2, id = ~Response.ID, estimate = "mm", by = ~IdentificationFactor)
y <- cj(na.omit(ApologyAcceptKOR), f2, id = ~Response.ID, estimate = "mm", by = ~IdentificationFactor)

x <- x %>%
  mutate(
    Country = "Japan")
x$Country <- as.factor(x$Country)

y <- y %>%
  mutate(
    Country = "Korea")
y$Country <- as.factor(y$Country)

z <- rbind(x,y)
z$Country <- as.factor(z$Country)

z$IdentificationFactor <- factor(z$IdentificationFactor, levels = c("Low ID", "High ID"))
z <- z %>%
  mutate(
    BY = Country)
plot(z, group = "IdentificationFactor", vline=5, xlim = c(4,6)) + ggplot2::facet_wrap(~BY, ncol = 2L)

# F test
cj_anova(ApologyAcceptJP, f2, id = ~Response.ID, by = ~IdentificationFactor)
cj_anova(ApologyAcceptKOR, f2, id = ~Response.ID, by = ~IdentificationFactor)


#### THE END of Figure ####
