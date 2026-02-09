library(cjoint)
library(dplyr)
library(car)
library(writexl)
library(ggpubr)

JP_Original <- read.csv("JP_9_Feb.csv", header = T)
KOR_Original <- read.csv("KOR_9_Feb.csv", header = T)

#### Remove first two rows of header for filtering #### 
JPClean <- JP_Original[-c(1, 2),]
KORClean <- KOR_Original[-c(1, 2),] 

#### Select Trust and Organizational Confidence Variables #### 
JP <- JPClean %>%
  dplyr::select(Trust_1, Trust_2, Trust_3, Trust_4, Trust_5, Trust_6,
                Organ.Confid._1, Organ.Confid._2, Organ.Confid._3,
                Organ.Confid._4, Organ.Confid._5, Organ.Confid._6,
                Organ.Confid._7, Organ.Confid._8, Organ.Confid._9,
                Organ.Confid._10) %>%
  dplyr::mutate(Data = "Conjoint")

KOR <- KORClean %>%
  dplyr::select(Trust_1, Trust_2, Trust_3, Trust_4, Trust_5, Trust_6,
                Organ.Confid._1, Organ.Confid._2, Organ.Confid._3,
                Organ.Confid._4, Organ.Confid._5, Organ.Confid._6,
                Organ.Confid._7, Organ.Confid._8, Organ.Confid._9,
                Organ.Confid._10)%>%
  dplyr::mutate(Data = "Conjoint")

#### Change data type as numeric #### 
JP[, c(1:16)] <- sapply(JP[, c(1:16)], as.numeric)
KOR[, c(1:16)] <- sapply(KOR[, c(1:16)], as.numeric)

#### Calculate mean scores in conjoint data set #### 
JP <- JP %>%
  mutate(MEAN_TRUST = rowMeans(select(JP, 1:6)), MEAN_ORGAN = rowMeans(select(JP, 7:16)))
KOR <- KOR %>%
  mutate(MEAN_TRUST = rowMeans(select(KOR, 1:6)), MEAN_ORGAN = rowMeans(select(KOR, 7:16)))


# WVS JP & KOR #
## JP_WVS data contains value from -2 to 4(i.e., -2 means No answer/refused, -1 means Dont know)
## KOR_WVS does NOT, all data have complete responses (N = 1245)
## rows with these values are removed (Original WVS Japanese Total N = 1353)
## After removal of incomplete data (N = 531)
load("WVS_W7.rdata")

#### Rename JP_WVS & KOR_WVS #### 

oldnames = c("Q58P", "Q59P", "Q60P", "Q61P", "Q62P", "Q63P",
             "Q64P","Q65P", "Q67P", "Q68P", "Q69P", "Q70P", "Q71P", "Q73P", "Q77P", "Q80P")
newnames = c("Trust_1", "Trust_2", "Trust_3", "Trust_4", "Trust_5", "Trust_6",
             "Organ.Confid._1", "Organ.Confid._2", "Organ.Confid._3", "Organ.Confid._4", "Organ.Confid._5",
             "Organ.Confid._6", "Organ.Confid._7", "Organ.Confid._8", "Organ.Confid._9", "Organ.Confid._10")

JP_WVS <- World_Values_Survey_Wave_7_Inverted_v2_0 %>%
  dplyr::filter(B_COUNTRY_ALPHA == "JPN") %>%
  dplyr::select(94:99, 100:101, 103:107, 109, 113, 116) %>%
  filter_all(all_vars(. > 0)) %>% 
  rename_with(~ newnames[which(oldnames == .x)], .cols = oldnames) %>%
  dplyr::mutate(Data = "WVS")

JP_WVS <- JP_WVS %>%
  dplyr::mutate(MEAN_TRUST = rowMeans(select(JP_WVS, 1:6)), MEAN_ORGAN = rowMeans(select(JP_WVS, 7:16)))

KOR_WVS <- World_Values_Survey_Wave_7_Inverted_v2_0 %>%
  dplyr::filter(B_COUNTRY_ALPHA == "KOR") %>%
  dplyr::select(94:99, 100:101, 103:107, 109, 113, 116) %>% 
  rename_with(~ newnames[which(oldnames == .x)], .cols = oldnames) %>%
  dplyr::mutate(Data = "WVS")

KOR_WVS <- KOR_WVS %>%
  dplyr::mutate(MEAN_TRUST = rowMeans(select(KOR_WVS, 1:6)), MEAN_ORGAN = rowMeans(select(KOR_WVS, 7:16)))


JP_WVS[, c(1:16)] <- sapply(JP_WVS[, c(1:16)], as.numeric)
KOR_WVS[, c(1:16)] <- sapply(KOR_WVS[, c(1:16)], as.numeric)

#### Combine conjoint and WVS JP & KOR data set separately #### 
JP_Combined <- rbind(JP, JP_WVS)
KOR_Combined <- rbind(KOR, KOR_WVS)

#### Normality test ####
with(JP_Combined, shapiro.test(MEAN_TRUST[Data == "Conjoint"]))
with(JP_Combined, shapiro.test(MEAN_TRUST[Data == "WVS"]))

with(JP_Combined, shapiro.test(MEAN_ORGAN[Data == "Conjoint"]))
with(JP_Combined, shapiro.test(MEAN_ORGAN[Data == "WVS"]))

with(KOR_Combined, shapiro.test(MEAN_TRUST[Data == "Conjoint"]))
with(KOR_Combined, shapiro.test(MEAN_TRUST[Data == "WVS"]))

with(KOR_Combined, shapiro.test(MEAN_ORGAN[Data == "Conjoint"]))
with(KOR_Combined, shapiro.test(MEAN_ORGAN[Data == "WVS"]))

#### Normality visualization JP ####
qqnorm(JP$MEAN_TRUST)
qqline(JP$MEAN_TRUST, col = "blue")

qqnorm(JP_WVS$MEAN_TRUST)
qqline(JP_WVS$MEAN_TRUST, col = "blue")

qqnorm(JP$MEAN_ORGAN)
qqline(JP$MEAN_ORGAN, col = "blue")

qqnorm(JP_WVS$MEAN_ORGAN)
qqline(JP_WVS$MEAN_ORGAN, col = "blue")

#### Normality visualization KOR #####
qqnorm(KOR$MEAN_TRUST)
qqline(KOR$MEAN_TRUST, col = "blue")

qqnorm(KOR_WVS$MEAN_TRUST)
qqline(KOR_WVS$MEAN_TRUST, col = "blue")

qqnorm(KOR$MEAN_ORGAN)
qqline(KOR$MEAN_ORGAN, col = "blue")

qqnorm(KOR_WVS$MEAN_ORGAN)
qqline(KOR_WVS$MEAN_ORGAN, col = "blue")

#### Normality not assumed in JP & KOR for both WVS and conjoint data ####

#### Non-parametric two-samples Wilcoxon rank test becoz normality not assumed ####
JP_TRUST_Diff_Wilcox <- wilcox.test(MEAN_TRUST ~ Data, data = JP_Combined, conf.int = T)
JP_TRUST_Diff_Wilcox

JP_ORGAN_Diff_Wilcox <- wilcox.test(MEAN_ORGAN ~ Data, data = JP_Combined, conf.int = T)
JP_ORGAN_Diff_Wilcox

KOR_TRUST_Diff_Wilcox <- wilcox.test(MEAN_TRUST ~ Data, data = KOR_Combined, conf.int = T)
KOR_TRUST_Diff_Wilcox

KOR_ORGAN_Diff_Wilcox <- wilcox.test(MEAN_ORGAN ~ Data, data = KOR_Combined, conf.int = T)
KOR_ORGAN_Diff_Wilcox

#### Levene tests ####
leveneTest(MEAN_TRUST ~ Data, data = JP_Combined)
leveneTest(MEAN_ORGAN ~ Data, data = JP_Combined)
leveneTest(MEAN_TRUST ~ Data, data = KOR_Combined)
leveneTest(MEAN_ORGAN ~ Data, data = KOR_Combined)

#### Trust and organizational confidence variance not assumed in JP & KOR ####

JP_TRUST_Diff <- t.test(MEAN_TRUST ~ Data, data = JP_Combined, var.equal = F)
JP_TRUST_Diff

JP_ORGAN_Diff <- t.test(MEAN_ORGAN ~ Data, data = JP_Combined, var.equal = F)
JP_ORGAN_Diff

KOR_TRUST_Diff <- t.test(MEAN_TRUST ~ Data, data = KOR_Combined, var.equal = F)
KOR_TRUST_Diff

KOR_ORGAN_Diff <- t.test(MEAN_ORGAN ~ Data, data = KOR_Combined, var.equal = F)
KOR_ORGAN_Diff



#### Plot ####

ggboxplot(JP_Combined, x = "Data", y = "MEAN_TRUST", 
          color = "Data", palette = c("#00AFBB", "#E7B800"),
          ylab = "Trust", xlab = "JP Data")

ggboxplot(JP_Combined, x = "Data", y = "MEAN_ORGAN", 
          color = "Data", palette = c("#00AFBB", "#E7B800"),
          ylab = "Organizational Conf.", xlab = "JP Data")

ggboxplot(KOR_Combined, x = "Data", y = "MEAN_TRUST", 
          color = "Data", palette = c("#00AFBB", "#E7B800"),
          ylab = "Trust", xlab = "KOR Data")

ggboxplot(KOR_Combined, x = "Data", y = "MEAN_ORGAN", 
          color = "Data", palette = c("#00AFBB", "#E7B800"),
          ylab = "Organizational Conf.", xlab = "KOR Data")