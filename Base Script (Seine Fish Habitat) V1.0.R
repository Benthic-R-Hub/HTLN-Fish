#install.packages("installr")
#library(installr)
#updateR()

                                                        ##VERSION 1.0##

                                                ##Seine Fish Habitat Analysis##

#After installing packages on your PC once, you do not need to run the packages again, but you do need to run
#the libraries every time you reopen RStudio.
#install.packages('vegan')
library(vegan)
#install.packages("dplyr")
library(dplyr)                              #####################################
                                            ##Start here after loading packages##
                                            #####################################

#Copy the file address for the exported Database spreadsheets here. Make sure they are saved as .csv files.
HabCS<-read.csv("C:/Users/ccheri/Documents/R/DB Exports/Fish DB Exports/TAPR Fish/CrossSectionalInfo_SE.csv")  #These are the raw habitat data.
HabRC<-read.csv("C:/Users/ccheri/Documents/R/DB Exports/Fish DB Exports/TAPR Fish/ShinerRiparianCorridor.csv")
HabSS<-read.csv("C:/Users/ccheri/Documents/R/DB Exports/Fish DB Exports/TAPR Fish/ShinerSubstrate.csv")

#Before we get started, let's change any -999 values to NA's in our dataframe.
HabCS[HabCS == "-999"] <- as.numeric("NA")
HabRC[HabRC == "-999"] <- as.numeric("NA")
HabSS[HabSS == "-999"] <- as.numeric("NA")

                                    ###Starting with Cross Section Data###

#The next three lines add a Tag column to the dataframe which will allow stats to be organized and averaged by reach across years.
new<-data.frame(cbind(HabCS$Season, HabCS$LocationID))
new$Tag<-apply(new,1,paste,collapse="")
HabCS<-mutate(HabCS, Tag = new$Tag)

#Now to find the final stats (averages, standard error, variance, etc.) for each season.
#We need to create a formula for standard error
se <- function(x) sqrt(var(x) / length(x)) # or se <- function(x) sd(x)/sqrt(length(x))

#We also need to create a function to calculate 95% confidence intervals.
z = qnorm(0.025)
conf <- function(x) abs(z * se(x))

#The following many lines of script below give us cross section summary statistics for all cross section Habitat data from our 
#sites across all years.
HabCS_summary <- HabCS %>%
  filter(!is.na(Tag)) %>%
  group_by(Season, LocationID, Tag) %>%
  summarise(Width_Avg = mean(na.omit(Width_m)), Width_Error = se(na.omit(Width_m)), Width_Stdev = sd(na.omit(Width_m)), 
            Width_Min = min(na.omit(Width_m)), Width_Max = max(na.omit(Width_m)), Width_conf = conf(na.omit(Width_m)),
            Depth_Avg = mean(na.omit(Depth_cm)), Depth_Error = se(na.omit(Depth_cm)), Depth_Stdev = sd(na.omit(Depth_cm)), 
            Depth_Min = min(na.omit(Depth_cm)), Depth_Max = max(na.omit(Depth_cm)), Depth_conf = conf(na.omit(Depth_cm)),
            Velocity_Avg = mean(na.omit(Velocity_ms)), Velocity_Error = se(na.omit(Velocity_ms)), 
            Velocity_Stdev = sd(na.omit(Velocity_ms)), Velocity_Min = min(na.omit(Velocity_ms)), 
            Velocity_Max = max(na.omit(Velocity_ms)), Velocity_conf = conf(na.omit(Velocity_ms)))

#Let's see those summary stats!
HabCS_summary

#We'll remove the Tag column to clean up the summary dataframe.
HabCS_summary$Tag <- NULL

#Now we'll save the Cross Section summary as a .csv file so that we can load it into a new R script that we'll use to make
#various plots.

write.csv(HabCS_summary, "C:/Users/ccheri/Documents/R/Summaries/Park Fish Summaries/TAPR/HabCS_summary.csv") #You will need to change the name and
                                                                                                             #address accordingly.


                                          ###Next is Riparian Corridor Data###

#The next three lines add a Tag column to the dataframe which will allow stats to be organized and averaged by reach and side across years.
new2<-data.frame(cbind(HabRC$Season, HabRC$LocationID, HabRC$SampleLocation))
new2$Tag<-apply(new2,1,paste,collapse="")
HabRC<-mutate(HabRC, Tag = new2$Tag)

#The following many lines of script below give us Riparian Corridor summary statistics for all Riparian Corridor Habitat data from our 
#sites across all years.
HabRC_summary <- HabRC %>%
  filter(!is.na(Tag)) %>%                                                                     #Do we want the Mode here?
  group_by(Season, LocationID, ChannelType, SampleLocation, Tag) %>%      
  summarize(RC_0to25m_woodland = sum(RiparianCover_0to25_m == "1")/(Tag = n())*100,
            RC_0to25m_shrubs = sum(RiparianCover_0to25_m == "2")/(Tag = n())*100,
            RC_0to25m_prairie = sum(RiparianCover_0to25_m == "3")/(Tag = n())*100,
            RC_0to25m_pasture = sum(RiparianCover_0to25_m == "4")/(Tag = n())*100,
            RC_0to25m_lawn = sum(RiparianCover_0to25_m == "5")/(Tag = n())*100,
            RC_0to25m_crop = sum(RiparianCover_0to25_m == "6")/(Tag = n())*100,
            RC_0to25m_road = sum(RiparianCover_0to25_m == "7")/(Tag = n())*100,
            RC_0to25m_urban = sum(RiparianCover_0to25_m == "8")/(Tag = n())*100,
            RC_0to25m_other = sum(RiparianCover_0to25_m == "9")/(Tag = n())*100,
            RC_26to50m_woodland = sum(RiparianCover_26to50_m == "1")/(Tag = n())*100,
            RC_26to50m_shrubs = sum(RiparianCover_26to50_m == "2")/(Tag = n())*100,
            RC_26to50m_prairie = sum(RiparianCover_26to50_m == "3")/(Tag = n())*100,
            RC_26to50m_pasture = sum(RiparianCover_26to50_m == "4")/(Tag = n())*100,
            RC_26to50m_lawn = sum(RiparianCover_26to50_m == "5")/(Tag = n())*100,
            RC_26to50m_crop = sum(RiparianCover_26to50_m == "6")/(Tag = n())*100,
            RC_26to50m_road = sum(RiparianCover_26to50_m == "7")/(Tag = n())*100,
            RC_26to50m_urban = sum(RiparianCover_26to50_m == "8")/(Tag = n())*100,
            RC_26to50m_other = sum(RiparianCover_26to50_m == "9")/(Tag = n())*100,
            RC_51to75m_woodland = sum(RiparianCover_51to75_m == "1")/(Tag = n())*100,
            RC_51to75m_shrubs = sum(RiparianCover_51to75_m == "2")/(Tag = n())*100,
            RC_51to75m_prairie = sum(RiparianCover_51to75_m == "3")/(Tag = n())*100,
            RC_51to75m_pasture = sum(RiparianCover_51to75_m == "4")/(Tag = n())*100,
            RC_51to75m_lawn = sum(RiparianCover_51to75_m == "5")/(Tag = n())*100,
            RC_51to75m_crop = sum(RiparianCover_51to75_m == "6")/(Tag = n())*100,
            RC_51to75m_road = sum(RiparianCover_51to75_m == "7")/(Tag = n())*100,
            RC_51to75m_urban = sum(RiparianCover_51to75_m == "8")/(Tag = n())*100,
            RC_51to75m_other = sum(RiparianCover_51to75_m == "9")/(Tag = n())*100,
            RC_76to100m_woodland = sum(RiparianCover_76to100_m == "1")/(Tag = n())*100,
            RC_76to100m_shrubs = sum(RiparianCover_76to100_m == "2")/(Tag = n())*100,
            RC_76to100m_prairie = sum(RiparianCover_76to100_m == "3")/(Tag = n())*100,
            RC_76to100m_pasture = sum(RiparianCover_76to100_m == "4")/(Tag = n())*100,
            RC_76to100m_lawn = sum(RiparianCover_76to100_m == "5")/(Tag = n())*100,
            RC_76to100m_crop = sum(RiparianCover_76to100_m == "6")/(Tag = n())*100,
            RC_76to100m_road = sum(RiparianCover_76to100_m == "7")/(Tag = n())*100,
            RC_76to100m_urban = sum(RiparianCover_76to100_m == "8")/(Tag = n())*100,
            RC_76to100m_other = sum(RiparianCover_76to100_m == "9")/(Tag = n())*100,
            RC_over100m_woodland = sum(RiparianCover_GT100_m == "1")/(Tag = n())*100,
            RC_over100m_shrubs = sum(RiparianCover_GT100_m == "2")/(Tag = n())*100,
            RC_over100m_prairie = sum(RiparianCover_GT100_m == "3")/(Tag = n())*100,
            RC_over100m_pasture = sum(RiparianCover_GT100_m == "4")/(Tag = n())*100,
            RC_over100m_lawn = sum(RiparianCover_GT100_m == "5")/(Tag = n())*100,
            RC_over100m_crop = sum(RiparianCover_GT100_m == "6")/(Tag = n())*100,
            RC_over100m_road = sum(RiparianCover_GT100_m == "7")/(Tag = n())*100,
            RC_over100m_urban = sum(RiparianCover_GT100_m == "8")/(Tag = n())*100,
            RC_over100m_other = sum(RiparianCover_GT100_m == "9")/(Tag = n())*100,
            BankErosion_Avg = mean(na.omit(StreamBankErosion_DaubenmireCoverMidpoint)), 
            BankErosion_Error = se(na.omit(StreamBankErosion_DaubenmireCoverMidpoint)),
            BankErosion_Stdev = sd(na.omit(StreamBankErosion_DaubenmireCoverMidpoint)), 
            BankErosion_Min = min(na.omit(StreamBankErosion_DaubenmireCoverMidpoint)), 
            BankErosion_Max = max(na.omit(StreamBankErosion_DaubenmireCoverMidpoint)), 
            BankErosion_conf = conf(na.omit(StreamBankErosion_DaubenmireCoverMidpoint)))

#Let's see those summary stats!
HabRC_summary

#We'll remove the Tag column to clean up the summary dataframe.
HabRC_summary$Tag <- NULL

#Now we'll save the Fish Cover summary as a .csv file so that we can load it into a new R script that we'll use to make
#various plots.

write.csv(HabRC_summary, "C:/Users/ccheri/Documents/R/Summaries/Park Fish Summaries/TAPR/HabRC_summary.csv") #You will need to change the name and
                                                                                                             #address accordingly.


                                             ###Last is Site Substrate Data###

#The next three lines add a Tag column to the dataframe which will allow stats to be organized and averaged by reach across years.
new3<-data.frame(cbind(HabSS$Season, HabSS$LocationID))
new3$Tag<-apply(new3,1,paste,collapse="")
HabSS<-mutate(HabSS, Tag = new3$Tag)

#Next we'll convert categories to midpoints in the dataframe.
HabSS$SiteNumber <- NULL
HabSS[HabSS=="1"]<-0.5
HabSS[HabSS=="2"]<-3.5
HabSS[HabSS=="3"]<-15
HabSS[HabSS=="4"]<-37.5
HabSS[HabSS=="5"]<-62.5
HabSS[HabSS=="6"]<-85
HabSS[HabSS=="7"]<-97.5

#The following many lines of script below give us site substrate summary statistics for all site substrate Habitat data from our 
#sites across all years.
HabSS_summary <- HabSS %>%
  filter(!is.na(Tag)) %>%
  group_by(Season, LocationID, ChannelType, Tag) %>%      
  summarize(Muck_Avg = mean(na.omit(Muck)), Muck_Error = se(na.omit(Muck)), Muck_Stdev = sd(na.omit(Muck)),
            Muck_Min = min(na.omit(Muck)), Muck_Max = max(na.omit(Muck)), Muck_conf = conf(na.omit(Muck)),
            Detritus_Avg = mean(na.omit(Detritus)), Detritus_Error = se(na.omit(Detritus)), Detritus_Stdev = sd(na.omit(Detritus)),
            Detritus_Min = min(na.omit(Detritus)), Detritus_Max = max(na.omit(Detritus)), Detritus_conf = conf(na.omit(Detritus)),
            Silt_Avg = mean(na.omit(Silt)), Silt_Error = se(na.omit(Silt)), Silt_Stdev = sd(na.omit(Silt)),
            Silt_Min = min(na.omit(Silt)), Silt_Max = max(na.omit(Silt)), Silt_conf = conf(na.omit(Silt)),
            Sand_Avg = mean(na.omit(Sand)), Sand_Error = se(na.omit(Sand)), Sand_Stdev = sd(na.omit(Sand)),
            Sand_Min = min(na.omit(Sand)), Sand_Max = max(na.omit(Sand)), Sand_conf = conf(na.omit(Sand)),
            Pea_gravel_Avg = mean(na.omit(Pea_gravel)), Pea_gravel_Error = se(na.omit(Pea_gravel)), 
            Pea_gravel_Stdev = sd(na.omit(Pea_gravel)), Pea_gravel_Min = min(na.omit(Pea_gravel)), 
            Pea_gravel_Max = max(na.omit(Pea_gravel)), Pea_gravel_conf = conf(na.omit(Pea_gravel)),
            Coarse_gravel_Avg = mean(na.omit(Coarse_gravel)), Coarse_gravel_Error = se(na.omit(Coarse_gravel)), 
            Coarse_gravel_Stdev = sd(na.omit(Coarse_gravel)), Coarse_gravel_Min = min(na.omit(Coarse_gravel)), 
            Coarse_gravel_Max = max(na.omit(Coarse_gravel)), Coarse_gravel_conf = conf(na.omit(Coarse_gravel)),
            Cobble_Avg = mean(na.omit(Cobble)), Cobble_Error = se(na.omit(Cobble)), Cobble_Stdev = sd(na.omit(Cobble)), 
            Cobble_Min = min(na.omit(Cobble)), Cobble_Max = max(na.omit(Cobble)), Cobble_conf = conf(na.omit(Cobble)),
            Boulder_Avg = mean(na.omit(Boulder)), Boulder_Error = se(na.omit(Boulder)), Boulder_Stdev = sd(na.omit(Boulder)), 
            Boulder_Min = min(na.omit(Boulder)), Boulder_Max = max(na.omit(Boulder)), Boulder_conf = conf(na.omit(Boulder)),
            Bedrock_Avg = mean(na.omit(Bedrock)), Bedrock_Error = se(na.omit(Bedrock)), Bedrock_Stdev = sd(na.omit(Bedrock)), 
            Bedrock_Min = min(na.omit(Bedrock)), Bedrock_Max = max(na.omit(Bedrock)), Bedrock_conf = conf(na.omit(Bedrock)),
            Hardpan_Avg = mean(na.omit(Hardpan_shale)), Hardpan_Error = se(na.omit(Hardpan_shale)), 
            Hardpan_Stdev = sd(na.omit(Hardpan_shale)), Hardpan_Min = min(na.omit(Hardpan_shale)), 
            Hardpan_Max = max(na.omit(Hardpan_shale)), Hardpan_conf = conf(na.omit(Hardpan_shale)))

#Let's see those summary stats!
HabSS_summary

#We'll remove the Tag column to clean up the summary dataframe.
HabSS_summary$Tag <- NULL

#Now we'll save the Site Substrate summary as a .csv file so that we can load it into a new R script that we'll use to make
#various plots.

write.csv(HabSS_summary, "C:/Users/ccheri/Documents/R/Summaries/Park Fish Summaries/TAPR/HabSS_summary.csv") #You will need to change the name and
                                                                                                             #address accordingly.

