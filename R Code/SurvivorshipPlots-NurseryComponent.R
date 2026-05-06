# Survivorship Stacked Bar graphs for Container Experiment (Nursery)

library(readr)
library(tidyverse)
library(readxl)
library(ggplot2)

clean <- read_csv("recleanedNurseryContainerExperimentData.csv")
view(clean)

#Setting factors and numbers
ID <- clean$`Propagule ID` <- as.factor(clean$`Propagule ID`)
monitoringsesh <- clean$`Monitoring Session` <- as.numeric(clean$`Monitoring Session`)
tank <- clean$`Location` <- as.factor(clean$`Location`)
treatment <- clean$`Treatment` <- as.factor(clean$`Treatment`)
survivorship <- clean$`Dead/Alive/Dying` <- as.factor(clean$`Dead/Alive/Dying`)

#Structure of data set
str(clean)

#Quantifying survivorship
survivorship_count <- clean %>% count(clean$`Dead/Alive/Dying`)
print(survivorship_count)

#Removing NAs from focused data set
clean_summary <- clean %>%
  group_by(`Monitoring Session`, `Treatment`, `Dead/Alive/Dying`) %>%
  summarise(survivorship_count = n(), .groups = "drop")

#Re-ordering Dead, Dying, Alive for aesthetics
orderedsurvivorship <- factor(clean_summary$`Dead/Alive/Dying`, levels = c("A", "DY", "D"))

#Survivorship plotting
survivorplots <- clean_summary %>%
  filter(Treatment %in% c("BB", "CC", "TP")) %>%
  filter(!is.na(Treatment),!is.na (`Dead/Alive/Dying`)) %>%
  ggplot(aes(x = `Monitoring Session`,
             y = survivorship_count,
             fill = `Dead/Alive/Dying`)) +
  geom_bar(stat = "identity",
           position = "fill") +
  facet_wrap(~ Treatment) +
  scale_y_continuous(labels = scales::percent) +
  labs(title = "Survivorship of Three Container Types per Monitoring Session",
       x = "Monitoring Session",
       y = "Proportion",
       fill = "Survivorship") +
  scale_fill_manual(values = c("D" = "darkorange", "DY" = "goldenrod1", "A" = "forestgreen"))+
  theme_minimal()

survivorplots #This works! Still not re-ordered tho...
view(clean_summary)

#Meeting with KR - 2/20/26------------------------------------------------------

#Plotting total count per monitoring session instead of proportion
countplot <- clean_summary %>%
  ggplot(aes(x = `Monitoring Session`, y = survivorship_count, 
             fill = `Dead/Alive/Dying`))+
  geom_col(position = "stack")+
  facet_wrap(~Treatment)

countplot

countplot <- clean_summary %>%
  filter(`Dead/Alive/Dying` == "A") %>% 
  ggplot(aes(x = `Monitoring Session`, y = survivorship_count, 
             fill = `Dead/Alive/Dying`))+
  geom_col(position = "stack")+
  facet_wrap(~Treatment)

countplot
#---------------------------------------------

#Finding and cleaning problem children plants
nurserymonclean <- read_csv("nurserymonclean-022026wKR.csv")

#UNIQUE - finding the number of what is in each column
unique(nurserymonclean$`Monitoring Session`)
unique(nurserymonclean$Treatment)
unique(nurserymonclean$`Dead/Alive/Dying`)

ID <- nurserymonclean$`Propagule ID` <- as.factor(nurserymonclean$`Propagule ID`)
monitoringsesh <- nurserymonclean$`Monitoring Session` <- as.numeric(nurserymonclean$`Monitoring Session`)
tank <- nurserymonclean$`Location` <- as.factor(nurserymonclean$`Location`)
treatment <- nurserymonclean$`Treatment` <- as.factor(nurserymonclean$`Treatment`)
survivorship <- nurserymonclean$`Dead/Alive/Dying` <- as.factor(nurserymonclean$`Dead/Alive/Dying`)

moncheck <- nurserymonclean %>%
  group_by(nurserymonclean$`Monitoring Session`, nurserymonclean$`Propagule ID`) %>%
  summarise(n=n()) %>%
  filter(n>1)
view(moncheck) # Viewing which monitoring sessions have duplicate Propagule IDs

#Creating a pivot table to show totals - using group_by and summarise
pivot <- nurserymonclean %>%
  group_by(Treatment,`Monitoring Session`) %>%
  summarise(count=n()) %>%
  pivot_wider(names_from = `Monitoring Session`, values_from = count)
# pivot table that shows total number of plants in each treatment (rows) per each monitoring session (column names)
view(pivot)

#What next
# How many monitoring sessions was each plant included in

#------------------------------------------------------------------------
# 2/23/26 Monitoring Check
moncheck <- read_csv("022326 ConExpMonCheck.csv")

#Checking specific factors
unique(moncheck$`Dead/Alive/Dying`)
unique(moncheck$`Monitoring Session`)
unique(moncheck$Treatment)

#Creating Factors and Numbers for visualization
ID <- moncheck$`Propagule ID` <- as.factor(moncheck$`Propagule ID`)
monitoringsesh <- moncheck$`Monitoring Session` <- as.numeric(moncheck$`Monitoring Session`)
tank <- moncheck$`Location` <- as.factor(moncheck$`Location`)
treatment <- moncheck$`Treatment` <- as.factor(moncheck$`Treatment`)
survivorship <- moncheck$`Dead/Alive/Dying` <- as.factor(moncheck$`Dead/Alive/Dying`)

#Viewing if there are any duplicate IDs in the Monitoring Sessions
check1 <- moncheck %>%
  group_by(moncheck$`Monitoring Session`, moncheck$`Propagule ID`) %>%
  summarise(n=n()) %>%
  filter(n>1)
view(check1) 

# 2/25/26 Monitoring Check
moncheck2 <- read_csv("022526 ConExpMonCheck.csv")

#Checking specific factors
unique(moncheck2$`Dead/Alive/Dying`)
unique(moncheck2$`Monitoring Session`)
unique(moncheck2$Treatment)

#Creating Factors and Numbers for visualization
ID <- moncheck2$`Propagule ID` <- as.factor(moncheck2$`Propagule ID`)
monitoringsesh <- moncheck2$`Monitoring Session` <- as.numeric(moncheck2$`Monitoring Session`)
tank <- moncheck2$`Location` <- as.factor(moncheck2$`Location`)
treatment <- moncheck2$`Treatment` <- as.factor(moncheck2$`Treatment`)
survivorship <- moncheck2$`Dead/Alive/Dying` <- as.factor(moncheck2$`Dead/Alive/Dying`)

#Viewing if there are any duplicate IDs in the Monitoring Sessions
check2 <- moncheck2 %>%
  group_by(moncheck2$`Monitoring Session`, moncheck2$`Propagule ID`) %>%
  summarise(n=n()) %>%
  filter(n>1)
view(check2) 
#All duplicates are now empty cells - duplicates removed (yay!)

#Creating a pivot table to show totals - using group_by and summarise
pivot2 <- moncheck2%>%
  group_by(Treatment,`Monitoring Session`) %>%
  summarise(count=n()) %>%
  pivot_wider(names_from = `Monitoring Session`, values_from = count)
# pivot table that shows total number of plants in each treatment (rows) per each monitoring session (column names)
view(pivot2)
 #Issues with plant count - Monitoring Session 10 only has 120, MS 12 only has 29(!), MS 18 only has 117
 # Session 12 is still being entered/cleaned, Session 10 only has 120 confirmed

#-------------------------------------------------------------------
# March 12, 2026 MK Data Analysis for Nursery Component
# This new csv should be thoroughly cleaned with many more NAs (which will be excluded from data analysis)

#Loading working directory and libraries
setwd("C:/Users/Myra Knowles/OneDrive/Desktop/Jobs/GRROE USVI/Container Experiment/R Code/csv files")
library(readr)
library(tidyverse)
library(readxl)
library(ggplot2)
library(Rmisc)
library(car)
library(rcompanion)
library(MASS)
library(reshape2)
library(broom)
library(abd)
library(gtsummary)
library(car)
library(dplyr)

#Reading in csv file
moncheck3 <- read_csv("031226 ConExpMonCheck.csv")

#Checking specific factors
unique(moncheck3$`Dead/Alive/Dying`) # Good, we have only 3 conditions: A, DY, D
unique(moncheck3$`Monitoring Session`) # Good, we have Sessions 1 -32 (combining 0.5 sessions)
unique(moncheck3$Treatment) # Good, we have only 3 treatments: TP, BB, CC

#Creating Factors and Numbers for visualization
ID <- moncheck3$`Propagule ID` <- as.factor(moncheck3$`Propagule ID`)
session <- moncheck3$`Monitoring Session` <- as.numeric(moncheck3$`Monitoring Session`)
tank <- moncheck3$`Location` <- as.factor(moncheck3$`Location`)
treatment <- moncheck3$`Treatment` <- as.factor(moncheck3$`Treatment`)
survivorship <- moncheck3$`Dead/Alive/Dying` <- as.factor(moncheck3$`Dead/Alive/Dying`)

#SURVIVORSHIP PLOTS
#Quantifying survivorship
survivorship_count <- moncheck3 %>% count(moncheck3$`Dead/Alive/Dying`)
print(survivorship_count)

#Removing NAs from survivorship dataset
mon3summary <- moncheck3 %>%
  group_by(`Monitoring Session`, `Treatment`, `Dead/Alive/Dying`) %>%
  dplyr::summarise(survivorship_count = n(), .groups = "drop")
view(mon3summary)

#Plotting survivorship
survivorplots <- mon3summary %>%
  filter(Treatment %in% c("BB", "CC", "TP")) %>%
  filter(!is.na(Treatment),!is.na (`Dead/Alive/Dying`)) %>%
  ggplot(aes(x = `Monitoring Session`,
             y = survivorship_count,
             fill = `Dead/Alive/Dying`)) +
  geom_bar(stat = "identity",
           position = "fill") +
  facet_wrap(~ Treatment) +
  scale_y_continuous(labels = scales::percent) +
  labs(title = "Survivorship of Three Container Types per Monitoring Session",
       x = "Monitoring Session",
       y = "Proportion",
       fill = "Survivorship") +
  scale_fill_manual(values = c("D" = "darkorange","A" = "forestgreen"))+
  theme_minimal()
survivorplots



#Re-running csv file with only A or D
moncheck3 <- read_csv("031226 ConExpMonCheck.csv")

#Checking specific factors
unique(moncheck3$`Dead/Alive/Aing`) # Good, we have only 2 conditions: A and D
unique(moncheck3$`Monitoring Session`) # Good, we have Sessions 1 - 32 (combining 0.5 sessions)
unique(moncheck3$Treatment) # Good, we have only 3 treatments: TP, BB, CC

#Creating Factors and Numbers for visualization
ID <- moncheck3$`Propagule ID` <- as.factor(moncheck3$`Propagule ID`)
session <- moncheck3$`Monitoring Session` <- as.numeric(moncheck3$`Monitoring Session`)
tank <- moncheck3$`Location` <- as.factor(moncheck3$`Location`)
treatment <- moncheck3$`Treatment` <- as.factor(moncheck3$`Treatment`)
survivorship <- moncheck3$`Dead/Alive/Aing` <- as.factor(moncheck3$`Dead/Alive/Aing`)

#SURVIVORSHIP PLOTS
#Quantifying survivorship
survivorship_count <- moncheck3 %>% count(moncheck3$`Dead/Alive/Aing`)
print(survivorship_count)

#Removing NAs from survivorship dataset
mon3summary <- moncheck3 %>%
  group_by(`Monitoring Session`, `Treatment`, `Dead/Alive/Aing`, `Propagule ID`) %>%
  filter(Treatment %in% c("BB", "CC", "TP")) %>%
  filter(!is.na(`Propagule ID`)) %>%
  dplyr::summarise(survivorship_count = n(), .groups = "drop")
view(mon3summary)

#Plotting survivorship
survivorplots <- mon3summary %>%
  filter(Treatment %in% c("BB", "CC", "TP")) %>%
  filter(!is.na(Treatment),!is.na (`Dead/Alive/Aing`), !is.na(`Propagule ID`)) %>%
  ggplot(aes(x = `Monitoring Session`,
             y = survivorship_count,
             fill = `Dead/Alive/Aing`)) +
  geom_bar(stat = "identity",
           position = "stack") +
  facet_wrap(~ Treatment) +
  labs(title = "Survivorship of Three Container Types per Monitoring Session",
       x = "Monitoring Session",
       y = "Count of Plants",
       fill = "Survivorship") +
  scale_fill_manual(values = c("D" = "darkorange","A" = "forestgreen"))+
  theme_minimal()
survivorplots

#Statistical analysis for Alive vs Dead based on Treatment - GLMM
mon3summary$Alive <- ifelse(mon3summary$`Dead/Alive/Aing` == "A",1,0)

library(lme4)
model <- glmer(Alive~Treatment*`Monitoring Session`+
                 (1|`Propagule ID`),
               data = mon3summary,
               family = binomial)
# According to ChatGPT (yuck), this above tests:
# - Treatment effect (do the treatments differ overall?)
# - Session effect (how survival changes over time)
# - Treatment * Session interaction (whether treatments change differently over time)

anova(model)
#Analysis of Variance Table
#                               npar Sum Sq Mean Sq F value
#Treatment                         2   0.77  0.3869  0.3869
#`Monitoring Session`             31 368.60 11.8902 11.8902 <<<<
#Treatment:`Monitoring Session`   62  67.64  1.0910  1.0910

library(emmeans)
emmeans(model, pairwise~Treatment) #Not sure how to interpret this, need to double check research

# ChatGPT graphs (to double check/research with time)
library(survival)
mon3summary$`Monitoring Session`<-as.numeric(mon3summary$`Monitoring Session`)
survmang <- Surv(time=mon3summary$`Monitoring Session`,
                 event = mon3summary$`Dead/Alive/Aing`=="D")

fit <- survfit(survmang~Treatment, data = mon3summary)
plot(fit,
     xlab = "Monitoring Sessions",
     ylab = "Survival Probability",
     main = "Plot by Treatment",
     col = c("blue", "orange")) +
legend("topright",
            legend = c("Alive", "Dead"),
            col = c("blue", "orange"),
            lty = 1)

#Growth trends - Averages of epicotyl length differences over time

moncheck3$`Epicotyl length (cm)` <- as.numeric(moncheck3$`Epicotyl length (cm)`)
unique(moncheck3$`Monitoring Session`)
count(moncheck3$`Monitoring Session`)

moncheck3$`Monitoring Session` <- as.factor(moncheck3$`Monitoring Session`)
count(moncheck3$`Monitoring Session`)

str(moncheck3)

moncheck3$`Monitoring Session`<- factor(moncheck3$`Monitoring Session`, 
                                        levels=as.character(1:32))

install.packages("plotrix")
library(plotrix)
view(moncheck3)

# Cleaning Session 22 epicotyl length - removing letters?

#Tree pot average epicotyl length over time
episum_tp <- moncheck3 %>%
  group_by(Treatment, `Monitoring Session`) %>%
  filter(Treatment == "TP" & !is.na(`Propagule ID`)&`Dead/Alive/Aing` == "A") %>%
  dplyr::summarise(
    mean = mean(`Epicotyl length (cm)`, na.rm = TRUE),
    sd = sd(`Epicotyl length (cm)`, na.rm = TRUE),
    se = std.error(`Epicotyl length (cm)`))
view(episum_tp) #This works! Gets the mean epicotyl length over all monitoring sessions - to be used for future continuous data analysis

tp <- lm(mean ~ `Monitoring Session`, data = episum_tp)
print(coef(tp))
summary(tp)
abline(tp)
slope <- coef(tp)["Monitoring Session"]
print(slope)
# From Excel -> TP regression: y = 0.2789x + 6.6529, R^2 = 0.7902

#Bio-bag average epicotyl length over time
episum_bb <- moncheck3 %>%
  group_by(Treatment, `Monitoring Session`) %>%
  filter(Treatment == "BB" & !is.na(`Propagule ID`)&`Dead/Alive/Aing` == "A") %>%
  dplyr::summarise(
    mean = mean(`Epicotyl length (cm)`, na.rm = TRUE),
    sd = sd(`Epicotyl length (cm)`, na.rm = TRUE),
    se = std.error(`Epicotyl length (cm)`))
view(episum_bb)

#From Excel -> BB regression: y = 0.275x + 4.7431, R^2 = 0.9089

#Cone-tainer average epicotyl length over time
episum_cc <- moncheck3 %>%
  group_by(Treatment, `Monitoring Session`) %>%
  filter(Treatment == "CC" & !is.na(`Propagule ID`)&`Dead/Alive/Aing` == "A") %>%
  dplyr::summarise(
    mean = mean(`Epicotyl length (cm)`, na.rm = TRUE),
    sd = sd(`Epicotyl length (cm)`, na.rm = TRUE),
    se = std.error(`Epicotyl length (cm)`))
view(episum_cc)

#From Excel -> CC regression: y = 0.2274x + 6.9289, R^2 = 0.7202

episum_total <- moncheck3 %>%
  group_by(Treatment, `Monitoring Session`) %>%
  filter(Treatment %in% c("BB", "CC", "TP")) %>%
  filter(!is.na(`Propagule ID`)&`Dead/Alive/Aing` == "A") %>%
  dplyr::summarise(
    mean = mean(`Epicotyl length (cm)`, na.rm = TRUE),
    sd = sd(`Epicotyl length (cm)`, na.rm = TRUE),
    se = std.error(`Epicotyl length (cm)`))
view(episum_total)

#Visualize on line graph
ggplot(episum_total, aes(x = `Monitoring Session`, y = mean, 
                         color = Treatment, group = Treatment))+
  geom_line(position = position_dodge(0.1))+
  geom_point(position = position_dodge(0.1), size = 2)+
  geom_ribbon(
    aes(ymin = mean - se, ymax = mean + se, fill = Treatment),
    alpha = 0.2,
    colour = NA)+
  labs(
    title = "Mean Epicotyl Length Trends based on Treatment",
    x = "Monitoring Session",
    y = "Mean Epicotyl Length (cm)"
  ) +
  theme_minimal()
# This works!

#Visualize on bar graph
ggplot(episum_total, aes(x = `Monitoring Session`, y = mean, 
                         fill = Treatment))+
  geom_col(position = "dodge")+
  labs(
    title = "Mean Epicotyl Length based on Treatment",
    x = "Monitoring Session",
    y = "Mean Epicotyl Length (cm)"
  ) +
  scale_fill_manual(values = c("BB" = "navy","CC" = "grey", "TP" = "skyblue"))+
  theme_minimal()
# This works, but not as pretty or focused to look at - probably won't use

#Linear regression to get best fit and overall numeric trend of growth
ggplot(episum_total, aes(x=`Monitoring Session`, y=mean, colour = Treatment))+
  geom_point()+
  geom_smooth(method="lm", se = FALSE)+
  labs(title = "Linear Regression Models of Average Epicotyl Length based on Treatment",
       x = "Monitoring Session",
       y = "Mean Epicotyl Length (cm)")


# 3/19 Meeting with KR - Removing dates of missing plants~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# 1. KR - switching plants that "D" once back to "A" if rest of time is "A"
# 1.5 Plotting all epicotyl lengths per treatment to find epicotyl re-growth
# 2. Looking and re-cleaning Session 22 epicotyl length, then look for outliers
# 3. Looking at re-growth models per treatment (maybe 20 per treatment at most)? *Back-burner*
# 4. Plot Kaplan-Meyer survival staircase, then run analysis for that
# Lit review for Nursery analysis
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# 4. Comparing count of A half way (MS 16) and fully (MS 32), then comparing with Chi-Squared test 

#Next meeting: GitHub Crash-Course!

# 2. Session 22 is has correct epicotyl length data
setwd("C:/Users/Myra Knowles/OneDrive/Desktop/Jobs/GRROE USVI/Container Experiment/R Code/csv files")

moncheck4 <- read_csv("031926 ConExpMonCheck.csv")

#Checking specific factors
unique(moncheck4$`Dead/Alive`) # Good, we have only 2 conditions: A and D
unique(moncheck4$`Monitoring Session`) # Good, we have Sessions 1 - 32 (combining 0.5 sessions)
unique(moncheck4$Treatment) # Good, we have only 3 treatments: TP, BB, CC

#Creating Factors and Numbers for visualization
ID <- moncheck4$`Propagule ID` <- as.factor(moncheck4$`Propagule ID`)
session <- moncheck4$`Monitoring Session` <- as.numeric(moncheck4$`Monitoring Session`)
tank <- moncheck4$`Location` <- as.factor(moncheck4$`Location`)
treatment <- moncheck4$`Treatment` <- as.factor(moncheck4$`Treatment`)
survivorship <- moncheck4$`Dead/Alive` <- as.factor(moncheck4$`Dead/Alive`)

#SURVIVORSHIP PLOTS
#Quantifying survivorship
survivor_count <- moncheck4 %>% count(moncheck4$`Dead/Alive`)
print(survivor_count)

#Tree pot Survivorship
survivor_tp <- moncheck4 %>%
  group_by(Treatment, `Monitoring Session`) %>%
  filter(Treatment == "TP" & !is.na(`Propagule ID`) & !is.na(`Dead/Alive`)) %>%
  count(`Dead/Alive`)
print(survivor_tp)

ggplot(survivor_tp, aes (x = `Monitoring Session`, y = n, 
                         color = `Dead/Alive`, group = `Dead/Alive`))+
  geom_line(position = position_dodge(0.1))+
  geom_point(position = position_dodge(0.1), size = 2)+
  labs(
    title = "Survivor Count for Tree Pot Treatment",
    x = "Monitoring Session",
    y = "Count of Plants")+
  theme_minimal()

ggplot(survivor_tp, aes (x = `Monitoring Session`, y = n, 
                           fill = `Dead/Alive`))+
  geom_col(position = "dodge")+
  labs(
    title = "Survivor Count for Tree Pot Treatment",
    x = "Monitoring Session",
    y = "Count of Plants")+
  theme_minimal()
# Between Session 3 and Session 15, there is a grand increase in D 
# that is not reflected later

#Biobag Survivorship
survivor_bb <- moncheck4 %>%
  group_by(Treatment, `Monitoring Session`) %>%
  filter(Treatment == "BB" & !is.na(`Propagule ID`) & !is.na(`Dead/Alive`)) %>%
  count(`Dead/Alive`)
print(survivor_bb)

ggplot(survivor_bb, aes (x = `Monitoring Session`, y = n, 
                         color = `Dead/Alive`, group = `Dead/Alive`))+
  geom_line(position = position_dodge(0.1))+
  geom_point(position = position_dodge(0.1), size = 2)+
  labs(
    title = "Survivor Count for Biobag Treatment",
    x = "Monitoring Session",
    y = "Count of Plants")+
  theme_minimal()

ggplot(survivor_bb, aes (x = `Monitoring Session`, y = n, 
                         fill = `Dead/Alive`))+
  geom_col(position = "dodge")+
  labs(
    title = "Survivor Count for Biobag Treatment",
    x = "Monitoring Session",
    y = "Count of Plants")+
  theme_minimal()
# Between Monitoring Session 5 - 8, and Session 11 - 14, there was 
# a considerable jump in D that is not reflected later

#Cone-tainer Survivorship
survivor_cc <- moncheck4 %>%
  group_by(Treatment, `Monitoring Session`) %>%
  filter(Treatment == "CC" & !is.na(`Propagule ID`) & !is.na(`Dead/Alive`)) %>%
  count(`Dead/Alive`)
print(survivor_cc)

ggplot(survivor_cc, aes (x = `Monitoring Session`, y = n, 
                         color = `Dead/Alive`, group = `Dead/Alive`))+
  geom_line(position = position_dodge(0.1))+
  geom_point(position = position_dodge(0.1), size = 2)+
  labs(
    title = "Survivor Count for Cone-tainer Treatment",
    x = "Monitoring Session",
    y = "Count of Plants")+
  theme_minimal()

ggplot(survivor_cc, aes (x = `Monitoring Session`, y = n, 
                         fill = `Dead/Alive`))+
  geom_col(position = "dodge")+
  labs(
    title = "Survivor Count for Cone-tainer Treatment",
    x = "Monitoring Session",
    y = "Count of Plants")+
  theme_minimal()
# D and A proportions are mostly equivalent across all MS, 
# little variability

# 1. Finding plants that "died" but came back later
# Treatment A: Tree Pots

epilength_tp <- moncheck4 %>%
  group_by(`Monitoring Session`) %>%
  filter(Treatment == "TP" & !is.na(`Propagule ID`)) %>%
  dplyr::summarise(length = sum(`Epicotyl length (cm)`))
  pivot_wider(names_from = `Propagule ID`, values_from = `Epicotyl length (cm)`)
view(epilength_tp)

view(moncheck4)

# Follow-up after re-cleaning data in Excel... (it was faster, hopefully KR can help me understand where I went
# wrong in the code above because it wasn't giving me the pivot wider table I was looking for PLUS
# it was a lot faster to correct the csv data there, but I will learn R re-coding!)

# 3/20/2026~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
moncheck5 <- read_csv("C:/Users/Myra Knowles/OneDrive/Desktop/Jobs/GRROE USVI/Container Experiment/Container Experiment Data Analysis/clean ConExpMonCheck.csv")
View(moncheck5)
str(moncheck5)

#Checking specific factors
unique(moncheck5$`Dead/Alive`) # Good, we have only 2 conditions: A, D
unique(moncheck5$`Monitoring Session`) # Good, we have Sessions 1 -32 (combining 0.5 sessions)
unique(moncheck5$Treatment) # Good, we have only 3 treatments: TP, BB, CC

#Creating Factors and Numbers for visualization
ID <- moncheck5$`Propagule ID` <- as.factor(moncheck5$`Propagule ID`)
session <- moncheck5$`Monitoring Session` <- as.numeric(moncheck5$`Monitoring Session`)
tank <- moncheck5$`Location` <- as.factor(moncheck5$`Location`)
treatment <- moncheck5$`Treatment` <- as.factor(moncheck5$`Treatment`)
survivorship <- moncheck5$`Dead/Alive` <- as.factor(moncheck5$`Dead/Alive`)

moncheck_kr<-moncheck5%>%
  group_by(`Monitoring Session`,`Propagule ID`)%>%
  dplyr::summarise(n=n())%>%#total number of times monitored at each monitoring session
  filter(n>1)

#SURVIVORSHIP PLOTS
#Quantifying survivorship
survivorship_count <- moncheck5 %>% count(moncheck5$`Dead/Alive`)
print(survivorship_count)

#Removing NAs from survivorship dataset
mon5summary <- moncheck5 %>%
  group_by(`Monitoring Session`, `Treatment`, `Dead/Alive`) %>%
  dplyr::summarise(survivorship_count = n(), .groups = "drop")
view(mon5summary)

mon5summary_a <- mon5summary %>%
  filter(`Dead/Alive` == "A", rm.na = TRUE)
view(mon5summary_a)
install.packages("lme4")
install.packages("lmerTest")
install.packages("rstatix")
library(rstatix)

model_survivor <- lmer(survivorship_count~`Monitoring Session` +(1|Treatment), data = mon5summary_a)
model_slopesur <- lmer(survivorship_count~`Monitoring Session` + (`Monitoring Session`|Treatment), data = mon5summary_a)
summary(model_survivor)

plot(model_slopesur)

#NULL (below)
survivoranova <- anova_test(
  data = mon5summary_a,
  dv = survivorship_count,
  within = `Monitoring Session`,
  between = `Treatment`
)

#Anova test
survivoranova=aov(survivorship_count~`Treatment`, data=mon5summary_a)
survivoranova
summary(survivoranova) #p-value = 4.37e-14, let's see the graphs

leveneTest(survivorship_count~`Treatment`, data=mon5summary_a) #p-value = 0.5614, ok on the parametric test

shapiro.test(resid(survivoranova)) #p-value = 1.882e-13, definitely NOT normally distributed data
shapiro.test(log(resid(survivoranova))) #p-value = 0.0002545, still significant :/
shapiro.test(sqrt(resid(survivoranova))) #p-value = 0.0003274, still significant :/

#Need to use kruskal wallis test since the data is terribly not Normal
survivorkw <- kruskal.test(survivorship_count~`Treatment`, data=mon5summary_a)
survivorkw #p-value = 7.816e-13, significant <- post hoc to find which treatment is severely different
sur_pw <- pairwise.wilcox.test(mon5summary_a$survivorship_count, mon5summary_a$Treatment, p.adjut.method = "BH")
#Dunn's test 
print(dunn_test(survivorship_count~`Treatment`, data=mon5summary_a, p.adjust.method = "bonferroni"))

ggplot(mon5summary_a, aes(x= `Monitoring Session`, y = survivorship_count, fill = Treatment))+
  geom_col(position = "dodge")+
    labs(
      title = "Survivor Count per Treatment per Monitoring Session",
      x = "Monitoring Session",
      y = "Count of alive RHMA"
    ) +
    scale_fill_manual(values = c("BB" = "navy","CC" = "grey", "TP" = "skyblue"))+
    theme_minimal()

#Individual Monitoring Session Significance of A plants
#MS 1 - All the same
#MS 2
mon5summary_a2 <- mon5summary %>%
  filter(`Monitoring Session` == "2", rm.na = TRUE)
view(mon5summary_a2)
tbl <- xtabs(survivorship_count~Treatment+`Dead/Alive`, data = mon5summary_a2)
print(tbl)
chi2 <- chisq.test(tbl)
print(chi2) #not significant, p-value = 0.8563
chi2$expected 

#MS 3
mon5summary_a3 <- mon5summary %>%
  filter(`Monitoring Session` == "3", rm.na = TRUE)
tbl_ms3 <- xtabs(survivorship_count~Treatment+`Dead/Alive`, data = mon5summary_a3)
print(tbl_ms3)
chi3 <- chisq.test(tbl_ms3)
print(chi3) #not significant, p-value = 0.08869
chi3$expected 

#MS 4
mon5summary_a4 <- mon5summary %>%
  filter(`Monitoring Session` == "4", rm.na = TRUE)
tbl_ms4 <- xtabs(survivorship_count~Treatment+`Dead/Alive`, data = mon5summary_a4)
print(tbl_ms4)
#Dead/Alive
#Treatment  A  D
#BB        46 11
#CC        44  8
#TP        31 22

chi4 <- chisq.test(tbl_ms4, simulate.p.value = TRUE, B= 1e5)

print(chi4) #SIGNIFICANT, (ordinary) p-value = 0.00378, (simulated) p-value = 0.00356
# Pearson's Chi-squared test
#     data:  tbl_ms4
# X-squared = 11.157, df = 2, p-value = 0.003778
chi4$expected 
#Dead/Alive
#Treatment        A        D
#BB           42.57407 14.42593
#CC           38.83951 13.16049 <<<
#TP           39.58642 13.41358 <<<

#MS 5
mon5summary_a5 <- mon5summary %>%
  filter(`Monitoring Session` == "5", rm.na = TRUE)
tbl_ms5 <- xtabs(survivorship_count~Treatment+`Dead/Alive`, data = mon5summary_a5)
print(tbl_ms5)
chi5 <- chisq.test(tbl_ms5)
print(chi5) #SIGNIFICANT, p-value = 0.00973
chi5$expected 

#Plotting survivorship - proportion
survivorplots <- mon5summary %>%
  filter(Treatment %in% c("BB", "CC", "TP")) %>%
  filter(!is.na(Treatment),!is.na (`Dead/Alive`)) %>%
  ggplot(aes(x = `Monitoring Session`,
             y = survivorship_count,
             fill = `Dead/Alive`)) +
  geom_bar(stat = "identity",
           position = "fill") +
  facet_wrap(~ Treatment) +
  scale_y_continuous(labels = scales::percent) +
  labs(title = "Survivorship of Three Container Types per Monitoring Session",
       x = "Monitoring Session",
       y = "Proportion",
       fill = "Survivorship") +
  scale_fill_manual(values = c("D" = "darkorange","A" = "forestgreen"))+
  theme_minimal()
survivorplots
# CLEANEST PLOT IVE SEEN THUS FAR - yippee! General asymptote of dead plants with little variation
# General max dead percentage (from excel) - TP = ~50%, CC = ~23%, BB = ~47%
# Confounding factors - amount of total plants monitored per session, and inclusion of plants that came back to life 
# ^ latter comment is most pertinent to TP (6 plants regrew)

#Plotting survivorship - counts
survivorcount <- mon5summary %>%
  filter(Treatment %in% c("BB", "CC", "TP")) %>%
  filter(!is.na(Treatment),!is.na (`Dead/Alive`)) %>%
  ggplot(aes(x = `Monitoring Session`,
             y = survivorship_count,
             fill = `Dead/Alive`)) +
  geom_bar(stat = "identity",
           position = "stack") +
  facet_wrap(~ Treatment) +
  labs(title = "Survivorship of Three Container Types per Monitoring Session",
       x = "Monitoring Session",
       y = "Count of Plants",
       fill = "Survivorship") +
  scale_fill_manual(values = c("D" = "darkorange","A" = "forestgreen"))+
  theme_minimal()
survivorcount

# Survivorship curves
# Tree Pot survival
tp_curve <- moncheck5 %>%
  group_by(Treatment, `Monitoring Session`) %>%
  filter(Treatment == "TP" & !is.na(`Propagule ID`) & !is.na(`Dead/Alive`)) %>%
  count(`Dead/Alive`)
view(tp_curve)

tpcurve_plot <- tp_curve%>%
  filter(Treatment %in% c("TP") & `Dead/Alive` %in% c("D")) %>%
  filter(!is.na(Treatment),!is.na (`Dead/Alive`)) %>%
  ggplot(aes(x= `Monitoring Session`, y = n))+
  geom_point()
tpcurve_plot

ggplot(survivor_bb, aes (x = `Monitoring Session`, y = n, 
                         fill = `Dead/Alive`))+
  geom_col(position = "dodge")+
  labs(
    title = "Survivor Count for Biobag Treatment",
    x = "Monitoring Session",
    y = "Count of Plants")+
  theme_minimal()

# Re-running epicotyl graphs to see how cleaning up A and D propagules influenced visualization
episum_total2 <- moncheck5 %>%
  group_by(Treatment, `Monitoring Session`) %>%
  filter(Treatment %in% c("BB", "CC", "TP")) %>%
  filter(!is.na(`Propagule ID`)&`Dead/Alive` == "A") %>%
  dplyr::summarise(
    mean = mean(`Epicotyl length (cm)`, na.rm = TRUE),
    sd = sd(`Epicotyl length (cm)`, na.rm = TRUE),
    se = std.error(`Epicotyl length (cm)`))
view(episum_total2)

#Visualize on line graph
ggplot(episum_total2, aes(x = `Monitoring Session`, y = mean, 
                         color = Treatment, group = Treatment))+
  geom_line(position = position_dodge(0.1))+
  geom_point(position = position_dodge(0.1), size = 2)+
  geom_ribbon(
    aes(ymin = mean - se, ymax = mean + se, fill = Treatment),
    alpha = 0.2,
    colour = NA)+
  labs(
    title = "Mean Epicotyl Length Trends based on Treatment",
    x = "Monitoring Session",
    y = "Mean Epicotyl Length (cm)") +
  theme_minimal()
# This works!
# Notes - much MUCH cleaner compared to first run
# A. Notable spikes at Monitoring Sessions 24 (TP exclusive) and 28 (all 3 treatments)
#    Spikes may be attributed to adjustments to stress (leaning hypocotyls) or human variability
#    MS 10 dip = only 40 plants from each treatment were monitored, decreasing overall epi length mean
#    MS 20 dip = Highest number of D for TP = 27   

#Finding significance between mean epicotyl lengths per monitoring session
# Monitoring Session 1
msepi1 <- moncheck5 %>%
  group_by(Treatment, `Monitoring Session`) %>%
  filter(Treatment %in% c("BB", "CC", "TP")) %>%
  filter(!is.na(`Propagule ID`)&`Dead/Alive` == "A") %>% #NEED TO SOLIDIFY COUNT OF A
  filter(`Monitoring Session` == "1") %>%
  dplyr::summarise(
    mean = mean(`Epicotyl length (cm)`, na.rm = TRUE),
    sd = sd(`Epicotyl length (cm)`, na.rm = TRUE),
    se = std.error(`Epicotyl length (cm)`))
View(msepi1)

view(episum_total2)
epiANOVA=aov(mean~Treatment, data = episum_total2)
epiANOVA
summary(epiANOVA) #p-value = 0.00729 (SIGNIFICANT)

leveneTest(mean~Treatment, data = episum_total2) #p-value = 0.3509, need stronger ANOVA

shapiro.test(resid(epiANOVA)) #p-value = 4.33e-06, needs to be transformed (not NORMAL)
shapiro.test(log(resid(epiANOVA)))
shapiro.test(sqrt(resid(epiANOVA))) #p-value = 0.876 (YAY!)

#Trying Kruskal Wallis test
kruskal.test(mean~Treatment, data = episum_total2) #p-value = 0.0013 (SIGNIFICANT)
library(rstatix)
install.packages("FSA")
library(FSA)
dunnTest(mean~Treatment, data = episum_total2)

#Exploring leaf count
# Tree Pot
tp_leaf <- moncheck5 %>%
  group_by(Treatment, `Monitoring Session`) %>%
  filter(Treatment == "TP" & !is.na(`Propagule ID`) & !is.na(`Dead/Alive`)) %>%
  filter(`Dead/Alive` == "A") %>%
  dplyr::summarise(
    mean_leaf = mean(`Total leaf count`, na.rm = TRUE))
view(tp_leaf)

tpleaf_plot <- tp_leaf%>%
  ggplot(aes(x= `Monitoring Session`, y = mean_leaf))+
  geom_point() +
  geom_smooth(method = "lm", se = FALSE)
tpleaf_plot

model_tpleaf <- lm(mean_leaf ~ `Monitoring Session`, data = tp_leaf)
summary(model_tpleaf)
# y = 0.395x + 0.752 (R-squared: 0.9898)

#Biobag
bb_leaf <- moncheck5 %>%
  group_by(Treatment, `Monitoring Session`) %>%
  filter(Treatment == "BB" & !is.na(`Propagule ID`) & !is.na(`Dead/Alive`)) %>%
  filter(`Dead/Alive` == "A") %>%
  dplyr::summarise(
    mean_leafbb = mean(`Total leaf count`, na.rm = TRUE))
view(bb_leaf)

bbleaf_plot <- bb_leaf%>%
  ggplot(aes(x= `Monitoring Session`, y = mean_leafbb))+
  geom_point() +
  geom_smooth(method = "lm", se = FALSE)
bbleaf_plot

model_bbleaf <- lm(mean_leafbb ~ `Monitoring Session`, data = bb_leaf)
summary(model_bbleaf)
# y = 0.319x+ 0.661 (R-squared = 0.9798)

#Cone-tainer
cc_leaf <- moncheck5 %>%
  group_by(Treatment, `Monitoring Session`) %>%
  filter(Treatment == "CC" & !is.na(`Propagule ID`) & !is.na(`Dead/Alive`)) %>%
  filter(`Dead/Alive` == "A") %>%
  dplyr::summarise(
    mean_leafcc = mean(`Total leaf count`, na.rm = TRUE))
view(cc_leaf)

ccleaf_plot <- cc_leaf%>%
  ggplot(aes(x= `Monitoring Session`, y = mean_leafcc))+
  geom_point() +
  geom_smooth(method = "lm", se = FALSE)
ccleaf_plot

model_ccleaf <- lm(mean_leafcc ~ `Monitoring Session`, data = cc_leaf)
summary(model_bbleaf)