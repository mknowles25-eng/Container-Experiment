#Container Experiment Biomass Analysis

library(tidyverse)
library(lme4)
library(dplyr)
library(data.table)
library(ggplot2)
library(readr)
library(Rmisc)
library(car)
library(rcompanion)
library(MASS)
library(reshape2)
library(broom)
library(abd)
library(gtsummary)
library(car)

setwd("C:/Users/Myra Knowles/OneDrive/Desktop/Jobs/GRROE USVI/Container Experiment/R Code/csv files")

biomass <- read.csv("Below Ground Biomass Project Raw Data - Wet vs Dry.csv")
view(biomass)

#Making Container Types into factors
CT <- biomass$Container.Type <- as.factor(biomass$Container.Type)
str(biomass)

#Radar charts
install.packages("fmsb")
library(fmsb)

radarchart(biomass)

#Leaf Mass Difference
class(biomass$Wet.Leaf.Mass..g.)
biomass$Wet.Leaf.Mass..g. <- as.numeric(biomass$Wet.Leaf.Mass..g.)
wetleafSummary <- biomass %>% 
  group_by(Container.Type) %>% 
  dplyr::summarise(   # Specifically tells R to use dplyr
    mean = mean(Wet.Leaf.Mass..g., na.rm = TRUE), 
    sd = sd(Wet.Leaf.Mass..g., na.rm = TRUE))
wetleafSummary                                                  

# Container.Type  mean    sd
#<chr>            <dbl> <dbl>
#1 BB              28.8  4.89
#2 CC              21.5  1.92 (obvious tell)
#3 TP              29.7  5.11


wetleafanova=aov(Wet.Leaf.Mass..g.~Container.Type, data=biomass)
wetleafanova
summary(wetleafanova) #p-value = 8.55e-06, let's see the graphs

leveneTest(Wet.Leaf.Mass..g.~Container.Type, data=biomass) #p-value = 0.006436, need stronger ANOVA

shapiro.test(resid(wetleafanova)) #p-value = 0.8286, normally distributed data

wetleafwelch <- oneway.test(Wet.Leaf.Mass..g.~Container.Type, data = biomass, var.equal = FALSE)
wetleafwelch
#One-way analysis of means (not assuming equal variances)
#data:  Wet.Leaf.Mass..g. and Container.Type
#F = 25.43, num df = 2.000, denom df = 20.795, p-value = 2.591e-06 (SIGNIFICANT)

tukeywetleaf=TukeyHSD(wetleafanova,p.adj="holm")
tukeywetleaf
#$Container.Type
#diff        lwr       upr     p adj
#CC-BB -7.250957 -11.318128 -3.183786 0.0002800
#TP-BB  0.973675  -2.974431  4.921781 0.8204776
#TP-CC  8.224632   4.441104 12.008161 0.0000144 (CC is the main difference in overall raw leaf mass)

library(jmv)
jmv::ANOVA(formula = Wet.Leaf.Mass..g.~Container.Type,
           data = biomass,
           effectSize = "eta",
           postHoc = ~ Container.Type,
           postHocCorr = c("tukey", "none"))

#GGPLOT it!
ggplot(biomass,aes(x=Container.Type,y=Wet.Leaf.Mass..g., fill=Container.Type))+
  stat_summary(fun = mean, geom = "bar")+
  stat_summary(
    fun.data = "mean_se",
    geom = "errorbar",
    width = 0.2)+
  labs(
    title = "Mean Wet Leaf Mass based on Container Type",
    x = "Container Type",
    y = "Mean Wet Leaf Mass (g)")+
  theme(plot.title=element_text(hjust=0.5))+
  theme_bw()

#Leaf biomass
leafbioanova=aov(Dry.Leaf.Mass..g.~Container.Type, data=biomass)
leafbioanova
summary(leafbioanova) #p-value = 4.64e-06, let's see the graphs

leveneTest(Dry.Leaf.Mass..g.~Container.Type, data=biomass) #p-value = 0.01456, need stronger ANOVA

shapiro.test(resid(leafbioanova)) #p-value = 0.5152, normally distributed data

leafbiowelch <- oneway.test(Dry.Leaf.Mass..g.~Container.Type, data = biomass, var.equal = FALSE)
leafbiowelch

tukeyleafbio=TukeyHSD(leafbioanova,p.adj="holm")
tukeyleafbio

jmv::ANOVA(formula = Dry.Leaf.Mass..g.~Container.Type,
           data = biomass,
           effectSize = "eta",
           postHoc = ~ Container.Type,
           postHocCorr = c("tukey", "none"))

install.packages("ggsignif")
library(ggsignif)

leafbioSummary <- biomass %>% 
  group_by(Container.Type) %>% 
  dplyr::summarise(   # Specifically tells R to use dplyr
    mean = mean(Dry.Leaf.Mass..g., na.rm = TRUE), 
    sd = sd(Dry.Leaf.Mass..g., na.rm = TRUE),
    se = sd(Dry.Leaf.Mass..g.)/sqrt(length(Dry.Leaf.Mass..g.))) %>%
  mutate(labels = c("a", "b", "a"))
print(leafbioSummary)

biomass$labels = c("a", "b", "a")

ggplot(leafbioSummary,aes(x=Container.Type,y=mean, fill = Container.Type))+
  geom_bar(stat = "identity")+
  geom_errorbar(aes(ymin=mean-se, ymax = mean+se), width =0.2)+
  geom_text(aes(label=labels, y = mean+se),
                vjust = -0.5,
                size = 3)+
  labs(title ="Mean Leaf Biomass based on Container Type",
           x = "Container Type", y = "Mean Leaf Biomass (g)")+
  theme(plot.title=element_text(hjust=0.5))+
  theme_minimal()

#Mean Leaf Mass Differences---------------------------------------------------------
leafanova=aov(Net.Change~Container.Type, data=biomass)
leafanova
summary(leafanova)
#P-value = 0.00138, very statistically significant, checking other parameters to see if normal

leveneTest(Net.Change~Container.Type, data=biomass)
#P-value = 0.006594.... ugh, statistically significant variances - need to use stronger ANOVA tests, Welch's

shapiro.test(resid(leafanova))
#P-value = 0.9117, data is normally distributed!

#Using Welch's one-way anova
leafwelch <- oneway.test(Net.Change~Container.Type, data = biomass, var.equal = FALSE)
leafwelch
# data:  Net.Change and Container.Type
#F = 23.759, num df = 2.000, denom df = 21.099,
#p-value = 3.953e-06 (SIGNIFICANT)

#Post Hoc test - Tukey
tukeyleaf=TukeyHSD(leafanova, p.adj="holm")
tukeyleaf
#Tukey multiple comparisons of means
#95% family-wise confidence level

#Fit: aov(formula = Net.Change ~ Container.Type, data = biomass)

#$Container.Type
#diff       lwr       upr     p adj
#CC-BB -5.0163821 -7.848234 -2.184530 0.0003046
#TP-BB  0.4981688 -2.250782  3.247119 0.8984082
#TP-CC  5.5145509  2.880191  8.148911 0.0000268
          #CC has a significantly smaller leaf mass difference compared to BB and TP! 

#Graphical representation!
library(jmv)
jmv::ANOVA(formula = Net.Change ~ Container.Type,
           data = biomass,
           effectSize = "eta",
           postHoc = ~ Container.Type,
           postHocCorr = c("tukey", "none"))

#GGPLOT it!
ggplot(biomass,aes(x=Container.Type,y=Net.Change, fill=Container.Type))+
  stat_summary(fun = mean, geom = "bar")+
  stat_summary(
    fun.data = "mean_se",
    geom = "errorbar",
    width = 0.2)+
  labs(
    title = "Mean Leaf Mass Difference based on Container Type",
    x = "Container Type",
    y = "Mean Leaf Mass Difference (g)")+
  theme(plot.title=element_text(hjust=0.5))+
  theme_bw()

#Mean Stem Mass Differences---------------------------------------------------------

stemanova=aov(Net.Change.1~Container.Type, data=biomass)
stemanova
summary(stemanova)
#P-value = 0.113, not statistically significant

#Post Hoc test - Tukey
tukeystem=TukeyHSD(stemanova, p.adj="holm")
tukeystem
#Tukey multiple comparisons of means
#95% family-wise confidence level

#Fit: aov(formula = Net.Change.1 ~ Container.Type, data = biomass)

#$Container.Type
#diff        lwr      upr     p adj
#CC-BB -2.7740726 -7.3237485 1.775603 0.3088106
#TP-BB  0.8467979 -3.5696877 5.263284 0.8870293
#TP-CC  3.6208705 -0.6115132 7.853254 0.1062765
#No statistical stand outs

#Graphical representation - ggplot
ggplot(biomass,aes(x=Container.Type,y=Net.Change.1, fill=Container.Type))+
  stat_summary(fun = mean, geom = "bar")+
  stat_summary(
    fun.data = "mean_se",
    geom = "errorbar",
    width = 0.2)+
  labs(
    title = "Mean Stem Mass Difference based on Container Type",
    x = "Container Type",
    y = "Mean Stem Mass Difference (g)")+
  theme(plot.title=element_text(hjust=0.5))+
  theme_bw()

# Stem Biomass calculations
stembioanova=aov(Dry.Stem.Mass..g.~Container.Type, data=biomass)
stembioanova
summary(stembioanova) #p-value = 0.0817 (not stat significant)

#Mean Dead Root Mass Differences---------------------------------------------------------
dranova=aov(Net.Change.2~Container.Type, data=biomass)
dranova
summary(dranova)
#P-value = 0.187, not statistically significant

#Post Hoc test - Tukey
tukeydr=TukeyHSD(dranova, p.adj="holm")
tukeydr
#Tukey multiple comparisons of means
#95% family-wise confidence level


#Fit: aov(formula = Net.Change.2 ~ Container.Type, data = biomass)

#$Container.Type
#diff       lwr       upr     p adj
#CC-BB -0.08362619 -0.6178749 0.4506226 0.9231245
#TP-BB  0.27947917 -0.2391296 0.7980880 0.3966484
#TP-CC  0.36310536 -0.1338852 0.8600959 0.1895697

#Graphical representation!
library(jmv)
jmv::ANOVA(formula = Net.Change.2 ~ Container.Type,
           data = biomass,
           effectSize = "eta",
           postHoc = ~ Container.Type,
           postHocCorr = c("tukey", "none"))

#GGPLOT it!
ggplot(biomass,aes(x=Container.Type,y=Net.Change.2, fill=Container.Type))+
  stat_summary(fun = mean, geom = "bar")+
  stat_summary(
    fun.data = "mean_se",
    geom = "errorbar",
    width = 0.2)+
  labs(
    title = "Mean Dead Root Mass Difference based on Container Type",
    x = "Container Type",
    y = "Mean Dead Root Mass Difference (g)")+
  theme(plot.title=element_text(hjust=0.5))+
  theme_bw()

# Dead Root Biomass
drbioanova=aov(Dry.DR.Mass..g.~Container.Type, data=biomass)
drbioanova
summary(drbioanova) #p-value = 0.17 (not stat significant)

#Mean Fine Root Mass Differences---------------------------------------------------------
franova=aov(Net.Change.3~Container.Type, data=biomass)
franova
summary(franova)
#P-value = 0.402, not statistically significant

#Post Hoc test - Tukey
tukeyfr=TukeyHSD(franova, p.adj="holm")
tukeyfr
#Tukey multiple comparisons of means
#95% family-wise confidence level


#Fit: aov(formula = Net.Change.3 ~ Container.Type, data = biomass)

#$Container.Type
#diff       lwr       upr     p adj
#CC--BB  0.39892619 -0.3637848 1.1616372 0.4179433
#TP-BB  0.33968333 -0.4006996 1.0800663 0.5090615
#TP-CC -0.05924286 -0.7687628 0.6502771 0.9774585

#Graphical representation!
library(jmv)
jmv::ANOVA(formula = Net.Change.3 ~ Container.Type,
           data = biomass,
           effectSize = "eta",
           postHoc = ~ Container.Type,
           postHocCorr = c("tukey", "none"))

#GGPLOT it!
ggplot(biomass,aes(x=Container.Type,y=Net.Change.3, fill=Container.Type))+
  stat_summary(fun = mean, geom = "bar")+
  stat_summary(
    fun.data = "mean_se",
    geom = "errorbar",
    width = 0.2)+
  labs(
    title = "Mean Fine Root Mass Difference based on Container Type",
    x = "Container Type",
    y = "Mean Fine Root Mass Difference (g)")+
  theme(plot.title=element_text(hjust=0.5))+
  theme_bw()

# Fine Root Biomass
frbioanova=aov(Dry.FR.Mass..g.~Container.Type, data=biomass)
frbioanova
summary(frbioanova) #p-value = 0.000139 (statistically significant! Let's check other tests)

str(biomass)
biomass$Container.Type <- as.factor(biomass$Container.Type)

ggplot(biomass, aes(x=Container.Type, y=Dry.FR.Mass..g._tuk))+
  geom_bar(stat="identity")+
  theme_bw()

leveneTest(Dry.FR.Mass..g.~Container.Type, data=biomass)
#P-value = 0.004044.... ugh, statistically significant variances - need to use stronger ANOVA tests, Welch's

shapiro.test(resid(frbioanova))
#P-value = 0.03935, data is NOT normally distributed, have to transform!

shapiro.test(sqrt(resid(frbioanova))) #Still significant (p-value = 0.0072)... try to log it
shapiro.test(log(resid(frbioanova))) #p-value = 0.2421! Yay now, we can move forward

?transformTukey
biomass$Dry.FR.Mass..g._tuk=transformTukey(biomass$Dry.FR.Mass..g.,plotit=FALSE)
# Much better, (Shapiro-Wilks) p-value is definitely greater than 0.05 (0.6174)
FRtransmodel=lm(Dry.FR.Mass..g._tuk~Container.Type, data=biomass)
frbioanova2=aov(FRtransmodel)
summary(frbioanova2) #still stat significant: p-value = 8.36e-06

leveneTest(Dry.FR.Mass..g._tuk~Container.Type, data=biomass)
#Still significant, need to use stronger ANOVA - Welch's

frbio2 <- oneway.test(Dry.FR.Mass..g._tuk~Container.Type, data=biomass, var.equal=FALSE)
frbio2

#Since transformed with log, no need to rerun SW test, use Dry..._tuk for other analyses
TukeyHSD(frbioanova2, p.adj="holm")

jmv::ANOVA(formula = Dry.FR.Mass..g.~ Container.Type,
           data = biomass,
           effectSize = "eta",
           postHoc = ~ Container.Type,
           postHocCorr = c("tukey", "none"))

#something is off with the significance... BB has the lowest FR biomass compared to CC and TP, especially TP
#but post hoc is not showing significance against BB and TP....

#Mean Coarse Root Mass Differences---------------------------------------------------------
cranova=aov(Net.Change.4~Container.Type, data=biomass)
cranova
summary(cranova)
#P-value = 0.268, not statistically significant

#Post Hoc test - Tukey
tukeycr=TukeyHSD(cranova, p.adj="holm")
tukeycr
#Tukey multiple comparisons of means
#95% family-wise confidence level


#Fit: aov(formula = Net.Change.4 ~ Container.Type, data = biomass)

#$Container.Type
#           diff       lwr       upr     p adj
#CC-BB  2.977673 -1.429460  7.384805 0.2388468
#TP-BB  1.772852 -2.505263  6.050968 0.5753131
#TP-CC -1.204821 -5.304602 2.894961 0.7555737

#Graphical representation!
library(jmv)
jmv::ANOVA(formula = Net.Change.4 ~ Container.Type,
           data = biomass,
           effectSize = "eta",
           postHoc = ~ Container.Type,
           postHocCorr = c("tukey", "none"))

#GGPLOT it!
ggplot(biomass,aes(x=Container.Type,y=Net.Change.4, fill=Container.Type))+
  stat_summary(fun = mean, geom = "bar")+
  stat_summary(
    fun.data = "mean_se",
    geom = "errorbar",
    width = 0.2)+
  labs(
    title = "Mean Coarse Root Mass Difference based on Container Type",
    x = "Container Type",
    y = "Mean Coarse Root Mass Difference (g)")+
  theme(plot.title=element_text(hjust=0.5))+
  theme_bw()

#Coarse Root Biomass
crbioanova=aov(Dry.CR.Mass..g.~Container.Type, data=biomass)
crbioanova
summary(crbioanova) #not statistically significant (p-value = 0.638)

ggplot(biomass, aes(x=Container.Type, y=Dry.CR.Mass..g.)+
  geom_bar(stat="identity")+
  theme_bw())

meanCRbio <- biomass %>%
  group_by(Container.Type) %>%
  dplyr::summarize(
    meanCRbio = mean(Dry.CR.Mass..g.))

print(meanCRbio)

tukeycrbio=TukeyHSD(crbioanova, p.adj = "holm")
tukeycrbio

# Root:Shoot Rate---------------------------------------------------------------------
shoots <- biomass %>% 
  group_by(Container.Type) %>% 
  dplyr::summarise(
    mean_leaf = mean(Wet.Leaf.Mass..g., na.rm = TRUE),
    mean_stem = mean(Wet.Stem.Mass..g., na.rm = TRUE), 
    sd_leaf = sd(Wet.Leaf.Mass..g., na.rm = TRUE),
    sd_stem = sd(Wet.Stem.Mass..g., na.rm = TRUE))
view(shoots)

dryshoots <- biomass %>% 
  group_by(Container.Type) %>% 
  dplyr::summarise(
    mean_leaf = mean(Dry.Leaf.Mass..g., na.rm = TRUE),
    mean_stem = mean(Dry.Stem.Mass..g., na.rm = TRUE), 
    sd_leaf = sd(Dry.Leaf.Mass..g., na.rm = TRUE),
    sd_stem = sd(Dry.Stem.Mass..g., na.rm = TRUE))
view(dryshoots)


dryroots <- biomass %>% 
  group_by(Container.Type) %>% 
  dplyr::summarise(
    meandr = mean(Dry.DR.Mass..g., na.rm = TRUE),
    meanfr = mean(Dry.FR.Mass..g., na.rm = TRUE),
    meancr = mean(Dry.CR.Mass..g., na.rm = TRUE),
    sddr = sd(Dry.DR.Mass..g., na.rm = TRUE),
    sdfr = sd(Dry.FR.Mass..g., na.rm = TRUE),
    sdcr = sd(Dry.CR.Mass..g., na.rm = TRUE))
view(dryroots)

#Graphing-----------------------------------------------------------
plot(biomass$RootBiomass, biomass$ShootBiomass)
rootshoot = summary(lm(ShootBiomass~RootBiomass, data=biomass))
rootshoot #Statistically significant (p-value = 0.01844, but not correlated R^2= 0.1094)

#Linear regression values (R^2 adj, p-values)
#Including dead roots (below)
ccrootshoot= lm(ShootBiomass~RootBiomass, data = biomass,
                subset = Container.Type == "CC") #with all three root biomasses
summary(ccrootshoot) #R-squared adj = -0.0034, p-value = 0.3475

bbrootshoot = lm(ShootBiomass~RootBiomass, data = biomass,
                 subset = Container.Type == "BB")
summary(bbrootshoot) #R-squared adj = 0.01469, p-value = 0.306

tprootshoot = lm(ShootBiomass~RootBiomass, data = biomass,
                 subset = Container.Type == "TP")
summary(tprootshoot) #R-squared adj = 0.4403, p-value = 0.003028

#Without dead roots (below)
ccrootshoot_adj= lm(ShootBiomass~RootBiomass_FRCR, data = biomass,
                subset = Container.Type == "CC") #with all three root biomasses
summary(ccrootshoot_adj) #R-squared adj = 0.5596, p-value = 0.001263

bbrootshoot_adj = lm(ShootBiomass~RootBiomass_FRCR, data = biomass,
                 subset = Container.Type == "BB")
summary(bbrootshoot_adj) #R-squared adj = 0.8184, p-value = 3.247e-05

tprootshoot_adj = lm(ShootBiomass~RootBiomass_FRCR, data = biomass,
                 subset = Container.Type == "TP")
summary(tprootshoot_adj) #R-squared adj = 0.419, p-value = 0.004

#Individual R:S comparisons based on Container Type
kruskal.test(ShootBiomass~RootBiomass_FRCR, data = biomass,
             subset = Container.Type == "BB")
kruskal.test(ShootBiomass~RootBiomass_FRCR, data = biomass,
             subset = Container.Type == "CC")
kruskal.test(ShootBiomass~RootBiomass_FRCR, data = biomass,
             subset = Container.Type == "TP")

#R:S comparison across all three Container Types
kruskal.test((RootBiomass_FRCR/ShootBiomass)~Container.Type, 
             data = biomass)
# p-value = 2.825e-05, very significant!
kruskal.test(RS~Container.Type, data = biomass) #^ same deal

#Post-hoc test
library(rstatix)
print(dunn_test(RS~Container.Type, data=biomass, p.adjust.method = "bonferroni"))

# A tibble: 3 × 9
#.y.   group1 group2    n1    n2 statistic          p     p.adj   p.adj.signif
#* <chr> <chr>  <chr>  <int> <int>     <dbl>      <dbl>   <dbl>    <chr>       
#1 RS    BB     CC        12    14      2.05   0.0404     0.121     ns          
#2 RS    BB     TP        12    16     -2.27   0.0233     0.0700    ns          
#3 RS    CC     TP        14    16     -4.57   0.00000487 0.0000146 ****      

summary <- biomass %>%
  group_by(Container.Type) %>%
  dplyr::summarize(
    min_RS = min(RS),
    max_RS = max(RS),
    mean_RS = mean(RS),
    sd_RS = sd(RS),
    se_RS = sd(RS)/sqrt(length(RS)))
print(summary)

library(ggplot2)
#Scatterplot
ggplot(biomass, aes(RootBiomass_FRCR, ShootBiomass, color = Container.Type))+
  geom_point(size = 2)+
  geom_smooth(method = "lm", se = FALSE)+
  labs(title = "Root-Shoot Ratio by Treatment (Fine and Coarse roots Only)",
       x = "Root Biomass (g)",
       y = "Shoot Biomass (g)")+
  theme_minimal()

#Boxplots

rscomparisons <- list(c("BB", "CC"), c("BB", "TP"), c("CC", "TP"))
install.packages("ggpubr")
library(ggpubr)

ggplot(biomass, aes(x = Container.Type, y=RS, fill = Container.Type))+
  geom_boxplot()+
  geom_jitter(size = 1, width = 0.2, alpha = 0.5)+
  stat_compare_means(comparisons = rscomparisons,
                     label = "p.format")+
  labs(title = "Root-Shoot Ratio by Treatment (Fine and Coarse roots Only)",
       x = "Container Type",
       y = "Root-Shoot Ratio")+
  theme_minimal()

#Violin Charts
ggplot(biomass, aes(x = Container.Type, y=(RootBiomass_FRCR/ShootBiomass), fill = Container.Type))+
  geom_violin(alpha = 0.75)+
  geom_jitter() +
  labs(title = "Root-Shoot Ratio by Treatment (Fine and Coarse roots Only)",
       x = "Container Type",
       y = "Root-Shoot Ratio")+
  theme_minimal()+
  theme(legend.position = "none")


# I'm not sure we an use what's below since the data is not Normal~~~~~~~~~~~~~~~~~~~~~~
RSanova <- aov(RS~Container.Type, data = biomass)
summary(RSanova)
#p-value = 0.000425 (very significant!)

leveneTest(RS~Container.Type, data=biomass) #p-value = 0.5253, variance is equal 

shapiro.test(resid(RSanova)) #p-value = 2.229e-07, NOT normally distributed data
shapiro.test(sqrt(resid(RSanova))) #p-value = 0.665, much better 

?transformTukey

biomass$RStuk=transformTukey(biomass$RS,plotit=TRUE)
# Much better, (Shapiro-Wilks) p-value is definitely greater than 0.05 (0.8454)
RStransmodel=lm(RStuk~Container.Type, data=biomass)
RSanova2=aov(RStransmodel)
summary(RSanova2) #still stat significant: p-value = 2.67e-06

leveneTest(RStuk~Container.Type, data=biomass)
#Not significant

RS2 <- oneway.test(RStuk~Container.Type, data=biomass, var.equal=FALSE)
RS2

tukeyRS=TukeyHSD(RSanova, p.adj="holm")
tukeyRS #Mean RSR of TP appears to be the lowest

tukeyRS2=TukeyHSD(RSanova2, p.adj = "holm")
tukeyRS2

#  Tukey multiple comparisons of means
# 95% family-wise confidence level

#Fit: aov(formula = RStransmodel)

#$Container.Type
#             diff          lwr         upr     p adj
#CC-BB  0.08609456  0.009133886  0.16305523 0.0253479
#TP-BB -0.09078291 -0.165490583 -0.01607524 0.0140882
#TP-CC -0.17687747 -0.248470940 -0.10528399 0.0000014
