#install.packages("installr")
#library(installr)
#updateR()

                                                          ##HEHO Fish IBI Analysis##

#After installing packages on your PC once, you do not need to run the packages again, but you do need to run
#the libraries every time you reopen RStudio.
#install.packages('vegan')
library(vegan)
#install.packages("tidyverse")
library(tidyverse)                   
                                                    #####################################
                                                    ##Start here after loading packages##
                                                    #####################################

                                                            #######STEP 1#######

#Copy the file address for the exported Database spreadsheets here. Make sure they are saved as .csv files.
Fish<-read.csv("C:/Users/ccheri/Documents/R/DB Exports/Fish DB Exports/HEHO Fish/FishCommSppIndiv_EF.csv")  #This is the raw fish species data.
FGR<-read.csv("C:/Users/ccheri/Documents/R/DB Exports/Fish DB Exports/General Fish/tlu_TaxaSpecies.csv") #This contains FG, TC and reproductive classes.

#Before we get started, let's change any -999 values or blanks to NA's in our dataframe.
Fish[Fish == "-999"] <- as.numeric("NA")

Fish[Fish==""]<-NA

#The next several lines add a Tag column to both dataframes which will allow stats to be organized and averaged 
#according to specific reaches across years.
new<-data.frame(cbind(Fish$Season, Fish$LocationID))
new$Tag<-apply(new,1,paste,collapse="")
Fish<-mutate(Fish, Tag = new$Tag)

#Now we will remove unnecessary columns from the FGR dataframe so we can bind just the relevant columns to the main Fish dataframe.
FGR <- FGR[,c(1,3,6:8)]

#Create a TotalFish column and merge it as well.
TotFish <- Fish %>% 
  filter(!is.na(Tag)) %>%
  group_by(Tag) %>% 
  summarise(TotalFish = sum(NumObs))

#Now we'll merge the FGR and TotalFish dataframes.
Fish = merge(Fish, FGR, all=T)
Fish = merge(Fish, TotFish, all=T)

#Let's condense the Fish dataframe into just the columns we need to produce IBI scores now.
Fish <- Fish %>% 
  filter(!is.na(Tag)) %>%
  group_by(Season, LocationID, Tag, TaxonCode, AnomalyID, FamilyName, TaxaFishNumber, NumObs, ToleranceCode, TrophicClassification, 
           ReproductiveClassification, TotalFish) %>%
  summarise()

#Time for the initial summaries of the 12 metrics in this IBI.
#Metric 1
Fish2 <- Fish %>%
  group_by(Tag, TaxonCode, FamilyName, ToleranceCode, TrophicClassification) %>%
  summarise()
Summary1.1 <- Fish2 %>% 
  group_by(Tag) %>% 
  summarise(NumN = length(which(TaxonCode!='cypcar' | TaxonCode!='gamaff')))

#Metric 2

Summary1.2 <- Fish2 %>% 
  group_by(Tag) %>% 
  summarise(NumCat = length(which(FamilyName=='Catostomidae')))

#Metric 3
Summary1.3 <- Fish2 %>% 
  group_by(Tag) %>% 
  summarise(TCI = length(which(ToleranceCode=='I')))

#Metric 4
Summary1.4 <- Fish2 %>% 
  group_by(Tag) %>% 
  summarise(FGI = length(which(TrophicClassification=='I')))

#Metric 5
TopFish <- Fish %>% 
  filter(!is.na(Tag)) %>%
  group_by(Tag, TaxonCode) %>% 
  summarise(NumObs = sum(NumObs))
TopFish <- TopFish %>% 
  arrange(desc(NumObs)) %>% 
  group_by(Tag) %>% 
  summarise(NumObs) %>% 
  slice(1:3)
TopFish <- TopFish %>% 
  group_by(Tag) %>% 
  summarise(NumObs = sum(NumObs))
CompTF = merge(TotFish, TopFish, all=T)
Summary1.5 <- CompTF %>% 
  group_by(Tag) %>% 
  summarise(CompTF = (NumObs/TotalFish)*100)

#Metric 6
CompI = aggregate(NumObs~TrophicClassification + Tag, subset(Fish, TrophicClassification=='I'), sum)
CompI = merge(TotFish, CompI, all=T)
Summary1.6 <- CompI %>% 
  group_by(Tag) %>% 
  summarise(CompI = (NumObs/TotalFish)*100)
Summary1.6[is.na(Summary1.6)] <- 0

#Metric 7
CompO = aggregate(NumObs~TrophicClassification + Tag, subset(Fish, TrophicClassification=='DAI' | TrophicClassification=='DAIP' |
                                                             TrophicClassification=='AIP' ), sum)
CompO <- CompO %>% 
  group_by(Tag) %>% 
  summarise(NumObs = sum(NumObs))
CompO = merge(TotFish, CompO, all=T)
Summary1.7 <- CompO %>% 
  group_by(Tag) %>% 
  summarise(CompO = (NumObs/TotalFish)*100)
Summary1.7[is.na(Summary1.7)] <- 0

#Metric 8
CompTP = aggregate(NumObs~TrophicClassification + Tag, subset(Fish, TrophicClassification=='TP'), sum)
CompTP = merge(TotFish, CompTP, all=T)
Summary1.8 <- CompTP %>% 
  group_by(Tag) %>% 
  summarise(CompTP = (NumObs/TotalFish)*100)
Summary1.8[is.na(Summary1.8)] <- 0

#Metric 9
CompL = aggregate(NumObs~ReproductiveClassification + Tag, subset(Fish, ReproductiveClassification=='L'), sum)
CompL = merge(TotFish, CompL, all=T)
Summary1.9 <- CompL %>% 
  group_by(Tag) %>% 
  summarise(CompL = (NumObs/TotalFish)*100)
Summary1.9[is.na(Summary1.9)] <- 0

#Metric 10
TV = aggregate(NumObs~ToleranceCode + TaxonCode + Tag, subset(Fish, ToleranceCode=='I' | ToleranceCode=='M' | ToleranceCode=='T'), sum)
TV <- TV %>% 
  mutate(TVi = ifelse(ToleranceCode=='I', 0, 0),
         TVm = if_else(ToleranceCode=='M', 5, 0),
         TVt = if_else(ToleranceCode=='T', 10, 0))
TV$TV = (TV$TVi + TV$TVm + TV$TVt)
TV = merge(TotFish, TV, all=T)
TV$TVn = ((TV$TV * TV$NumObs)/(TV$TotalFish))
Summary1.10 <- TV %>%
  group_by(Tag) %>%
  summarise(TI = sum(TVn))

#Metric 11
ACPUE <- aggregate(NumObs~ToleranceCode + Tag, subset(Fish, ToleranceCode=='T'), sum)
ACPUE = merge(TotFish, ACPUE, all=T)
Summary1.11 <- ACPUE %>%
  group_by(Tag) %>%
  summarise(ACPUE = (TotalFish-NumObs)/4.93)

#Metric 12
CompAnom = aggregate(NumObs~AnomalyID + Tag, subset(Fish, AnomalyID!='N'), sum)
CompAnom <- CompAnom %>%
  group_by(Tag) %>%
  summarise(NumObs = sum(NumObs))
CompAnom = merge(TotFish, CompAnom, all=T)
Summary1.12 <- CompAnom %>% 
  group_by(Tag) %>% 
  summarise(CompAnom = (NumObs/TotalFish)*100)
Summary1.12[is.na(Summary1.12)] <- 0

#The following code creates a Raw Metric summary for export.
MRSummary <- Fish %>% 
  filter(!is.na(Tag)) %>%
  group_by(Season, LocationID, Tag) %>%
  summarise()

MRSummary <- cbind(MRSummary, MR1 = Summary1.1$NumN, MR2 = Summary1.2$NumCat, MR3 = Summary1.3$TCI, MR4 = Summary1.4$FGI, MR5 = Summary1.5$CompTF,
                   MR6 = Summary1.6$CompI, MR7 = Summary1.7$CompO, MR8 = Summary1.8$CompTP , MR9 = Summary1.9$CompL , MR10 = Summary1.10$TI,
                   MR11 = Summary1.11$ACPUE, MR12 = Summary1.12$CompAnom)

MSSummary <- MRSummary #This is just to keep the Tag column for step 2
MRSummary[,3] <- NULL

write.csv(MRSummary, "C:/Users/ccheri/Documents/R/Summaries/Park Fish Summaries/HEHO/HEHO_fish_MRSummary.csv") #You will need to change the 
                                                                                                               #name and address accordingly.

                                                            #######STEP 2#######

#Now we'll calculate the raw Metric Scores to produce an IBI score later.
#Metrics 1-12
MSSummary <- MSSummary %>% 
  group_by(Tag) %>%
  summarise(MS1 = (MR1/(16.67*0.437751))*10,
            MS2 = (MR2/(3.26*0.437751))*10,
            MS3 = (MR3/(5.71*0.437751))*10,
            MS4 = (MR4/(6*0.437751))*10,
            MS5 = ((100-MR5)/(39*0.437751))*10,
            MS6 = (MR6/(23.84*0.437751))*10,
            MS7 = ((80-MR7)/(80-(50-30.5*0.437751)))*10,
            MS8 = ((sqrt(MR8))/(2.67*0.437751-1.4))*10,
            MS9 = (MR9/(12*0.437751))*10,
            MS10 = ((10-MR10)/6.3)*10,
            MS11 = (MR11/100)*10,
            MS12 = (MR12))

                                                            #######STEP 3#######

#Let's first refine the raw Metric Scores for 5-10 as needed where the total fish caught is 100 or less.
#Metrics 5-10
MSSummary <- merge(MSSummary, TotFish, all=T)
MSSummary <- MSSummary %>% 
  mutate(UMT = ifelse(TotalFish<=100 & TotalFish<25, 0, 0),
         UT = ifelse(TotalFish<=100 & TotalFish>=25 & TotalFish<=50, 2.5, 0),
         MT = if_else(TotalFish<=100 & TotalFish>=50 & TotalFish<=75, 5, 0),
         LT = if_else(TotalFish<=100 & TotalFish>=75 & TotalFish<=100, 7.5, 0),
         LMT = if_else(TotalFish<=100 & TotalFish>100, 10, 0))
MSSummary$NT = (MSSummary$UMT + MSSummary$UT + MSSummary$MT + MSSummary$LT + MSSummary$LMT)
MSSummary <- MSSummary %>%
  group_by(Tag) %>%
  summarise(MS1 = MS1,
            MS2 = MS2,
            MS3 = MS3,
            MS4 = MS4,
            MS5 = ifelse(TotalFish<=100, NT, MS5),
            MS6 = ifelse(TotalFish<=100, NT, MS6),
            MS7 = ifelse(TotalFish<=100, NT, MS7),
            MS8 = ifelse(TotalFish<=100, NT, MS8),
            MS9 = ifelse(TotalFish<=100, NT, MS9),
            MS10 = ifelse(TotalFish<=100, NT, MS10),
            MS11 = MS11,
            MS12 = MS12)

                                                            #######STEP 4#######

#Now let's refine all raw Metric Scores 1-11 as needed.
#Metrics 1-11
MSSummary <- MSSummary %>% 
  mutate(MS1 = ifelse(MS1<0, 0, MS1),
         MS2 = ifelse(MS2<0, 0, MS2),
         MS3 = ifelse(MS3<0, 0, MS3),
         MS4 = ifelse(MS4<0, 0, MS4),
         MS5 = ifelse(MS5<0, 0, MS5),
         MS6 = ifelse(MS6<0, 0, MS6),
         MS7 = ifelse(MS7<0, 0, MS7),
         MS8 = ifelse(MS8<0, 0, MS8),
         MS9 = ifelse(MS9<0, 0, MS9),
         MS10 = ifelse(MS10<0, 0, MS10),
         MS11 = ifelse(MS11<0, 0, MS11))
MSSummary <- MSSummary %>% 
  mutate(MS1 = if_else(MS1>10, 10, MS1),
         MS2 = if_else(MS2>10, 10, MS2),
         MS3 = if_else(MS3>10, 10, MS3),
         MS4 = if_else(MS4>10, 10, MS4),
         MS5 = if_else(MS5>10, 10, MS5),
         MS6 = if_else(MS6>10, 10, MS6),
         MS7 = if_else(MS7>10, 10, MS7),
         MS8 = if_else(MS8>10, 10, MS8),
         MS9 = if_else(MS9>10, 10, MS9),
         MS10 = if_else(MS10>10, 10, MS10),
         MS11 = if_else(MS11>10, 10, MS11))

Fish <- Fish %>% 
  filter(!is.na(Tag)) %>%
  group_by(Season, LocationID, Tag) %>%
  summarise()

MSSummary = merge(Fish, MSSummary, all=T)

write.csv(MSSummary, "C:/Users/ccheri/Documents/R/Summaries/Park Fish Summaries/HEHO/HEHO_fish_MSSummary.csv") #You will need to change the 
#name and address accordingly.

                                                            #######STEP 5#######

#Now let's calculate the IBI.
#Metrics 1-11

IBISummary <- MSSummary %>%
  group_by(Season, LocationID, Tag) %>%
  summarise(IBI = ((MS1 + MS2 + MS3 + MS4 + MS5 + MS6 + MS7 + MS8 + MS9 + MS10 + MS11)*10)/11,
            MS12 = MS12)

                                                            #######STEP 6#######

#Finally, we'll adjust the final IBI score with the 12th Metric score and save the summary dataframe.
IBISummary <- merge(IBISummary, TotFish, all=T)
IBISummary <- IBISummary %>% 
  mutate(UMT = ifelse(MS12>=2 & MS12<=4 & TotalFish>100, 5, 0),
         UT = ifelse(MS12>=2 & MS12<=4 & TotalFish<100, 2.5, 0),
         LT = ifelse(MS12>4 & TotalFish>100, 10, 0),
         LMT = ifelse(MS12>4 & TotalFish<100, 5, 0))
IBISummary$NT = (IBISummary$UMT + IBISummary$UT + IBISummary$LT + IBISummary$LMT)
IBISummary <- IBISummary %>%
  group_by(Season, LocationID, Tag) %>%
  summarise(IBI = IBI-NT)

#Finally, we'll bind all of the metric scores to the same dataframe and sum them to come up with a final IBI score.
IBISummary <- IBISummary %>%
  group_by(Season, LocationID) %>%
  summarise(IBI = IBI)

#Lastly we'll save this summary as .csv file so that we can load them into a new R script that we'll use to make various plots.
write.csv(IBISummary, "C:/Users/ccheri/Documents/R/Summaries/Park Fish Summaries/HEHO/HEHO_fish_IBI.csv") #You will need to change the 
                                                                                                            #name and address accordingly.
