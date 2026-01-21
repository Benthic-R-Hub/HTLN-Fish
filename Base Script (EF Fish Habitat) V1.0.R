#install.packages("installr")
#library(installr)
#updateR()

                                                   ##VERSION 1.0##

                                            ##EF Fish Habitat Analysis##

#After installing packages on your PC once, you do not need to run the packages again, but you do need to run
#the libraries every time you reopen RStudio.
#install.packages('vegan')
library(vegan)
#install.packages("dplyr")
library(dplyr)                       #####################################
                                     ##Start here after loading packages##
                                     #####################################

#Copy the file address for the exported Database spreadsheets here. Make sure they are saved as .csv files.
HabCS<-read.csv("C:/Users/ccheri/Documents/R/DB Exports/Fish DB Exports/BUFF Fish/CrossSectionalInfo_EF.csv")  #These are the raw habitat data.
HabFC<-read.csv("C:/Users/ccheri/Documents/R/DB Exports/Fish DB Exports/BUFF Fish/FishCoverInfo.csv")
HabBM<-read.csv("C:/Users/ccheri/Documents/R/DB Exports/Fish DB Exports/BUFF Fish/BankMeasurements.csv")

#Before we get started, let's change any -999 values to NA's in our dataframe.
HabCS[HabCS == "-999"] <- as.numeric("NA")
HabFC[HabFC == "-999"] <- as.numeric("NA")
HabBM[HabBM == "-999"] <- as.numeric("NA")

                                    ###Starting with Cross Section Data###

#The next three lines add a Tag column to the dataframe which will allow stats to be organized and averaged 
#according to specific sites and channel types across years.
new<-data.frame(cbind(HabCS$Season, HabCS$LocationID, HabCS$ChannelType))
new$Tag<-apply(new,1,paste,collapse="")
HabCS<-mutate(HabCS, Tag = new$Tag)

#Now to find the final stats (averages, standard error, variance, etc.) for each season.
#We need to create a formula for standard error
se <- function(x) sqrt(var(x) / length(x)) # or se <- function(x) sd(x)/sqrt(length(x))

#We also need to create a function to calculate 95% confidence intervals.
z = qnorm(0.025)
conf <- function(x) abs(z * se(x))

#The following give us one width value per transect at a site.
HabCS_width <- HabCS %>%
  filter(!is.na(Tag)) %>%
  group_by(Season, LocationID, ChannelType, TransectNumber, Tag) %>%
  summarize(Width = mean(na.omit(Width_m)))

#Now we can calculate width statistics without using too many values that would give us erroneous error and CI values.
HabCS_WidthFinal <- HabCS_width %>%
  filter(!is.na(Tag)) %>%
  group_by(Season, LocationID, ChannelType, Tag) %>%
  summarize(Width_Avg = mean(na.omit(Width)), Width_Error = se(na.omit(Width)), Width_Stdev = sd(na.omit(Width)), 
            Width_Min = min(na.omit(Width)), Width_Max = max(na.omit(Width)), Width_conf = conf(na.omit(Width)))

#The following many lines of script below give us cross section summary statistics for all other cross section Habitat data from our 
#sites across all years.
HabCS_other <- HabCS %>%
  filter(!is.na(Tag)) %>%
  group_by(Season, LocationID, ChannelType, Tag) %>%
  summarize(Depth_Avg = mean(na.omit(Depth_cm)), Depth_Error = se(na.omit(Depth_cm)), Depth_Stdev = sd(na.omit(Depth_cm)), 
            Depth_Min = min(na.omit(Depth_cm)), Depth_Max = max(na.omit(Depth_cm)), Depth_conf = conf(na.omit(Depth_cm)),
            Velocity_Avg = mean(na.omit(Velocity_ms)), Velocity_Error = se(na.omit(Velocity_ms)), 
            Velocity_Stdev = sd(na.omit(Velocity_ms)), Velocity_Min = min(na.omit(Velocity_ms)), 
            Velocity_Max = max(na.omit(Velocity_ms)), Velocity_conf = conf(na.omit(Velocity_ms)),
            Substrate_Avg = mean(na.omit(DomSubstrate)), Substrate_Error = se(na.omit(DomSubstrate)), 
            Substrate_Stdev = sd(na.omit(DomSubstrate)), Substrate_Min = min(na.omit(DomSubstrate)), 
            Substrate_Max = max(na.omit(DomSubstrate)), Substrate_conf = conf(na.omit(DomSubstrate)),
            Sub_size_Avg = mean(na.omit(DomSubstrateMidpoint)), Sub_size_Error = se(na.omit(DomSubstrateMidpoint)), 
            Sub_size_Stdev = sd(na.omit(DomSubstrateMidpoint)), Sub_size_Min = min(na.omit(DomSubstrateMidpoint)), 
            Sub_size_Max = max(na.omit(DomSubstrateMidpoint)), Sub_size_conf = conf(na.omit(DomSubstrateMidpoint)),
            Embeddedness_Avg = mean(na.omit(EmbeddednessMidpoint)), Embeddedness_Error = se(na.omit(EmbeddednessMidpoint)),  
            Embeddedness_Stdev = sd(na.omit(EmbeddednessMidpoint)), Embeddedness_Min = min(na.omit(EmbeddednessMidpoint)),  
            Embeddedness_Max = max(na.omit(EmbeddednessMidpoint)), Embeddedness_conf = conf(na.omit(EmbeddednessMidpoint)),
            Canopy_Avg = mean(na.omit(CanopyCoverMidpoint)), Canopy_Error = se(na.omit(CanopyCoverMidpoint)), 
            Canopy_Stdev = sd(na.omit(CanopyCoverMidpoint)), Canopy_Min = min(na.omit(CanopyCoverMidpoint)), 
            Canopy_Max = max(na.omit(CanopyCoverMidpoint)), Canopy_conf = conf(na.omit(CanopyCoverMidpoint)))

#Now we'll bind the width stats to everything above.
HabCS_summary <- cbind(HabCS_other, HabCS_WidthFinal[,5:10])

#Let's see those summary stats!
HabCS_summary

#We'll remove the Tag column to clean up the summary dataframe.
HabCS_summary$Tag <- NULL

#Now we'll save the Cross Section summary as a .csv file so that we can load it into a new R script that we'll use to make
#various plots.

write.csv(HabCS_summary, "C:/Users/ccheri/Documents/R/Summaries/Park Fish Summaries/BUFF/HabCS_summary.csv") #You will need to change the name and
                                                                                                             #address accordingly.


                                    ###Next is Fish Cover Data###

#The next three lines add a Tag column to the dataframe which will allow stats to be organized and averaged 
#according to specific sites and channel types across years.
new2<-data.frame(cbind(HabFC$Season, HabFC$LocationID, HabFC$ChannelType))
new2$Tag<-apply(new2,1,paste,collapse="")
HabFC<-mutate(HabFC, Tag = new2$Tag)

#The following many lines of script below give us fish cover summary statistics for all fish cover Habitat data from our 
#sites across all years.
HabFC_summary <- HabFC %>%
  filter(!is.na(Tag)) %>%
  group_by(Season, LocationID, ChannelType, Tag) %>%      
  summarize(Algae_Avg = mean(na.omit(FilaAlgae))*100,
            Hydrophytes_Avg = mean(na.omit(HydroMoss))*100,
            Boulders_Avg = mean(na.omit(Boulders))*100,
            Artificial_Avg = mean(na.omit(Artificial))*100,
            SWD_Avg = mean(na.omit(SmallWoodDeb))*100,
            LWD_Avg = mean(na.omit(LargeWoodDeb))*100,
            Roots_Avg = mean(na.omit(TreesRoots))*100,
            Overhanging_Avg = mean(na.omit(OverhangVeg))*100,
            Undercut_Avg = mean(na.omit(UndercutBank))*100,
            Bluff_Avg = mean(na.omit(Bluff))*100)

#Let's see those summary stats!
HabFC_summary

#We'll remove the Tag column to clean up the summary dataframe.
HabFC_summary$Tag <- NULL

#Now we'll save the Fish Cover summary as a .csv file so that we can load it into a new R script that we'll use to make
#various plots.

write.csv(HabFC_summary, "C:/Users/ccheri/Documents/R/Summaries/Park Fish Summaries/BUFF/HabFC_summary.csv") #You will need to change the name and
                                                                                                             #address accordingly.


                                    ###Last is Bank Measurement Data###

#The next three lines add a Tag column to the dataframe which will allow stats to be organized and averaged 
#according to specific sites and channel types across years.
new3<-data.frame(cbind(HabBM$Season, HabBM$LocationID, HabBM$ChannelType))
new3$Tag<-apply(new3,1,paste,collapse="")
HabBM<-mutate(HabBM, Tag = new3$Tag)

#The following many lines of script below give us bank measurement summary statistics for all bank measurement Habitat data from our 
#sites across all years.

HabBM_summary <- HabBM %>%
  filter(!is.na(Tag)) %>%
  group_by(Season, LocationID, ChannelType, Tag) %>%      
  summarize(Angle_Under60 = sum(BankAngle == "1" | BankAngle == "2")/(Tag = n())*100,
            Angle_Over60 = sum(BankAngle == "3")/(Tag = n())*100,
            Veg_Over80 = sum(BankVegCover == "1")/(Tag = n())*100,
            Veg_50to80 = sum(BankVegCover == "2")/(Tag = n())*100,
            Veg_Under50 = sum(BankVegCover == "3" | BankVegCover == "4")/(Tag = n())*100,
            Height_Under1 = sum(BankHeight == "1")/(Tag = n())*100,
            Height_1to2 = sum(BankHeight == "2")/(Tag = n())*100,
            Height_2to3 = sum(BankHeight == "3")/(Tag = n())*100,
            Height_Over3 = sum(BankHeight == "4" | BankHeight == "5")/(Tag = n())*100,
            Sub_BedrockArtificial = sum(BankSubstrate == "1")/(Tag = n())*100,
            Sub_BoulderCobble = sum(BankSubstrate == "2")/(Tag = n())*100,
            Sub_Silt = sum(BankSubstrate == "5")/(Tag = n())*100,
            Sub_Sand = sum(BankSubstrate == "8")/(Tag = n())*100,
            Sub_GravelSand = sum(BankSubstrate == "10")/(Tag = n())*100,
            Trees_Avg = mean(na.omit(LargeTrees))*100,
            Shrubs_Avg = mean(na.omit(SmTreesShrubs))*100,
            Grasses_Avg = mean(na.omit(GrassForbes))*100,
            Bare_Avg = mean(na.omit(BareRockSediment))*100,
            Artificial_Avg = mean(na.omit(Artificial))*100)

#Let's see those summary stats!
HabBM_summary

#We'll remove the Tag column to clean up the summary dataframe.
HabBM_summary$Tag <- NULL

#Now we'll save the Fish Cover summary as a .csv file so that we can load it into a new R script that we'll use to make
#various plots.

write.csv(HabBM_summary, "C:/Users/ccheri/Documents/R/Summaries/Park Fish Summaries/BUFF/HabBM_summary.csv") #You will need to change the name and
                                                                                                             #address accordingly.

