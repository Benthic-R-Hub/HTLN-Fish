#install.packages("installr")
#library(installr)
#updateR()

                                            ##River, GWCA, WICR, & PERI Fish IBI Analysis##

#After installing packages on your PC once, you do not need to run the packages again, but you do need to run
#the libraries every time you reopen RStudio.
install.packages('vegan')
library(vegan)
install.packages("tidyverse")
library(tidyverse)                   
                                                #####################################
                                                ##Start here after loading packages##
                                                #####################################

                                                        #######STEP 1#######

#Copy the file address for the exported Database spreadsheets here. Make sure they are saved as .csv files.
Fish<-read.csv("C:/HopesFiles/HTLN/AquaticShares/FishRscripts/OZARoutput/OZAR_JM04_FishCommSppIndiv_EF.csv")  #This is the raw fish species data.
Watershed<-read.csv("C:/HopesFiles/HTLN/AquaticShares/FishRscripts/OZARoutput/OZAR_JM04_FishCommSampling_EF.csv") #This contains watershed area.
FGR<-read.csv("C:/HopesFiles/HTLN/AquaticShares/FishRscripts/tlu_TaxaSpecies.csv") #This contains FG and reproductive classes.

#Before we get started, let's change any -999 values or blanks to NA's in our dataframe.
Fish[Fish == "-999"] <- as.numeric("NA")

Fish[Fish==""]<-NA

#The next several lines add a Tag column to both dataframes which will allow stats to be organized and averaged 
#according to specific reaches across years.
new<-data.frame(cbind(Fish$Season, Fish$LocationID))
new$Tag<-apply(new,1,paste,collapse="")
Fish<-mutate(Fish, Tag = new$Tag)
new2<-data.frame(cbind(Watershed$Season, Watershed$LocationID))
new2$Tag<-apply(new2,1,paste,collapse="")
Watershed<-mutate(Watershed, Tag = new2$Tag)

#Now we will remove unnecessary columns from the Watershed and FGR dataframes so we can bind just the relevant 
#columns to the main Fish dataframe.
FGR <- FGR[,c(1,3, 6, 7,8)]

Watershed <- Watershed[,c(9, 10,12)]
#Condense further to one reach length and watershed area for the entire LocationID and Year (i.e. Tag)
Watershed <- Watershed %>% 
  group_by(Tag, ReachLength_m, StreamWatershedArea_sqkm) %>% 
  summarise()


#Now we'll merge the dataframes.
Fish = merge(Fish, Watershed, all=T)
Fish = merge(Fish, FGR, all=T)


#Condense the Fish dataframe back to orginial number of records prior to merge with FGR (taxa lookup table).
Fish <- Fish %>% 
  filter(!is.na(Tag)) %>%
  group_by(Season, LocationID, Tag, SamplingGear, ChannelType, TaxonCode, FamilyName, ScientificName, CommonName, TaxaFishNumber, AnomalyID, NumObs, 
           ReachLength_m, StreamWatershedArea_sqkm, ReproductiveClassification, TrophicClassification) %>%
  summarise()

#Create a TotalFish column and merge it as well.
TotFish <- Fish %>% 
  filter(!is.na(Tag)) %>%
  group_by(Tag) %>% 
  summarise(TotalFish = sum(NumObs))

#-----------------------------------------------------
#Calculation of Raw Metric Values for the 7 IBI metrics.

#Metric 1 Percent Individuals as Aligivorous/Herbivorous, Insectivorous, Piscivorous
CompAIP <- Fish %>% 
  filter(TrophicClassification=='AIP') %>%
  group_by(Tag) %>% 
  summarise(NumAIP = sum(NumObs, na.rm = TRUE))


CompAIP = merge(TotFish, CompAIP, all=T)

CompAIP$CompAIP = ((CompAIP$NumAIP/CompAIP$TotalFish)*100)
Summary1.1 <- CompAIP %>% 
  filter(!is.na(Tag)) %>%
  group_by(Tag, CompAIP) %>% 
  summarise()


#Metric 2 Percent Individuals with Anomalies
CompAnom <- Fish %>% 
  filter(AnomalyID != 'N') %>%
  group_by(Tag) %>% 
  summarise(NumAnom = sum(NumObs, na.rm = TRUE))

CompAnom = merge(TotFish, CompAnom, all=T)

Summary1.2 <- CompAnom %>% 
  group_by(Tag) %>% 
  summarise(CompAnom = (NumAnom/TotalFish)*100)
Summary1.2[is.na(Summary1.2)] <- 0


#Metric 3 Percent of Individuals as Green Sunfish, Bluegill, Yellow Bullhead, and Channel Catfish
CompGBYC <- Fish %>%
  filter(TaxonCode=='lepcya' | TaxonCode=='lepmac' | TaxonCode=='amenat' | 
          TaxonCode=='ictpun') %>%
  group_by(Tag) %>% 
  summarise(NumGBYC =  sum(NumObs, na.rm = TRUE))

CompGBYC = merge(TotFish, CompGBYC, all=T)

Summary1.3 <- CompGBYC %>% 
  filter(!is.na(Tag)) %>%
  group_by(Tag) %>% 
  summarise(CompGBYC = (NumGBYC/TotalFish)*100)
Summary1.3[is.na(Summary1.3)] <- 0


#Metric 4 Percent Individuals as invertivores  
CompI <- Fish %>% 
  filter(TrophicClassification=='I') %>%
  group_by(Tag) %>% 
  summarise(NumInv =  sum(NumObs, na.rm = TRUE))
              
            
CompI = merge(TotFish, CompI, all=T)
CompI$CompI = ((CompI$NumInv/CompI$TotalFish)*100)
Summary1.4 <- CompI %>% 
  filter(!is.na(Tag)) %>%
  group_by(Tag, CompI) %>% 
  summarise()

#Metric 5 Percent Individuals as Top Piscivores/Carnivores
CompTP <- Fish %>% 
  filter(TrophicClassification=='TP') %>%
  group_by(Tag) %>% 
  summarise(NumTP =  sum(NumObs, na.rm = TRUE))

CompTP = merge(TotFish, CompTP, all=T)

CompTP$CompTP = ((CompTP$NumTP/CompTP$TotalFish)*100)

Summary1.5 <- CompTP %>% 
  filter(!is.na(Tag)) %>%
  group_by(Tag, CompTP) %>% 
  summarise()
    

#Metric 6 Number Darter/Sculpin/Madtom species and Metric 7 Number of lithophilic spawning species: 
  #firstly, Fish_WS data set creates WS which is flagged as TRUE for Watershed Size < 800 sqkm (Small watershed) and FALSE for Watershed Size >= 800 sqkm (Big watershed)
  #secondly, Fish_BigWS uses only data from Big Watershed sites to calculate Metric 6A and Metric 7A
  #thirdly, Fish_SmWS uses only data from Small Watershed sites to calculate Metric 6B and Metric 7B

#Determines if watershed size (WS) is less than 800 sqkm or not for each site. 
#If less than 800 sqkm then WS is True (Small watershed), otherwise False (Big watershed)
Fish_WS <- Fish %>%
  group_by(Tag, TaxonCode, ReproductiveClassification, WS = StreamWatershedArea_sqkm<800, StreamWatershedArea_sqkm) %>%
  summarise()


#Keeps all the data where WS is false (Big watershed size) to calculate Metric 6A and Metric 7A
Fish_BigWS <- Fish_WS %>% filter(WS == 'FALSE')

#Metric 6A Darter/Sculpin/Madtom species in Big Watershed sites
Summary1.6A <- Fish_BigWS %>%
  group_by(Tag) %>%
  summarise(BigWS_6A = length(which(TaxonCode=='ethcra' | TaxonCode=='etheux' | TaxonCode=='ethaut' | TaxonCode=='ethzon' | TaxonCode=='cotcar'
                                  | TaxonCode=='notmay' | TaxonCode=='permac' | TaxonCode=='notflv' | TaxonCode=='ethuni' | TaxonCode=='etheri'
                                  | TaxonCode=='ethspp' | TaxonCode=='ethfla' | TaxonCode=='perevi' | TaxonCode=='ethble' | TaxonCode=='ethexi' 
                                  | TaxonCode=='ethnig' | TaxonCode=='cotimm' | TaxonCode=='percap' | TaxonCode=='cotbai' | TaxonCode=='ethrad' 
                                  | TaxonCode=='ethspe' | TaxonCode=='notlac' | TaxonCode=='notala' | TaxonCode=='ethcae' | TaxonCode=='cotspp' 
                                  | TaxonCode=='notexi' | TaxonCode=='notfla' | TaxonCode=='ethmih' | TaxonCode=='notgyr' | TaxonCode=='ntuspp'
                                  | TaxonCode=='ethjul')))

#Metric 7A Number of lithophilic spawning species in Big Watershed sites
Summary1.7A <- Fish_BigWS %>%
  group_by(Tag) %>%
  summarise(BigWS_7A = length(which(ReproductiveClassification=='L')))


#Keeps all the data where WS is true (Small watershed size) to calculate Metric 6B and Metric 7B
Fish_SmWS <- Fish_WS %>% filter(WS == 'TRUE')

#Metric 6B Number of Darter, Sculpin, Madtom species in Small Watershed sites
Summary1.6B <- Fish_SmWS %>%
  group_by(Tag, StreamWatershedArea_sqkm) %>%
  summarise(SmWS_6B = length(which(TaxonCode=='ethcra' | TaxonCode=='etheux' | TaxonCode=='ethaut' | TaxonCode=='ethzon' | TaxonCode=='cotcar'
                                    | TaxonCode=='notmay' | TaxonCode=='permac' | TaxonCode=='notflv' | TaxonCode=='ethuni' | TaxonCode=='etheri'
                                    | TaxonCode=='ethspp' | TaxonCode=='ethfla' | TaxonCode=='perevi' | TaxonCode=='ethble' | TaxonCode=='ethexi' 
                                    | TaxonCode=='ethnig' | TaxonCode=='cotimm' | TaxonCode=='percap' | TaxonCode=='cotbai' | TaxonCode=='ethrad' 
                                    | TaxonCode=='ethspe' | TaxonCode=='notlac' | TaxonCode=='notala' | TaxonCode=='ethcae' | TaxonCode=='cotspp' 
                                    | TaxonCode=='notexi' | TaxonCode=='notfla' | TaxonCode=='ethmih' | TaxonCode=='notgyr' | TaxonCode=='ntuspp'
                                    | TaxonCode=='ethjul')))

#Metric 7B Number of Lithophilic spawning species in Small Watershed sites
Summary1.7B <- Fish_SmWS %>%
  group_by(Tag, StreamWatershedArea_sqkm) %>%
  summarise(SmWS_7B = length(which(ReproductiveClassification=='L')))


#The following code creates a Raw Metric summary for export.
MRSummary <- Fish %>% 
  filter(!is.na(Tag)) %>%
  group_by(Season, LocationID, Tag) %>%
  summarise()

MRSummary <- cbind(MRSummary, MR1 = Summary1.1$CompAIP, MR2 = Summary1.2$CompAnom, MR3 = Summary1.3$CompGBYC, MR4 = Summary1.4$CompI, 
                   MR5 = Summary1.5$CompTP)
MRSummary = merge(MRSummary, Summary1.6A ,all = T)
MRSummary = merge(MRSummary, Summary1.7A ,all = T)
MRSummary = merge(MRSummary, Summary1.6B ,all = T)
MRSummary = merge(MRSummary, Summary1.7B ,all = T)
MRSummary[,1:2] <- NULL

write.csv(MRSummary, "C:/HopesFiles/HTLN/AquaticShares/FishRscripts/OZAR_JM04_fish_MRSummary.csv") #You will need to change the 
#name and address accordingly.


                                                        #######STEP 2#######
                                      #Adjust Raw Metric Values based on Lower and Upper Thresholds#

#Now to adjust the Lower threshold values for the first 3 metrics.
#Metric 1 Percent Aligivore/Invertivore/Piscivore
Summary1.1 <- Summary1.1 %>% 
  mutate(CompAIP = ifelse(CompAIP<0.22, 0.22, CompAIP))

#Metric 2  Percent Anomaly
Summary1.2 <- Summary1.2 %>% 
  mutate(CompAnom = ifelse(CompAnom<0.09, 0.09, CompAnom))

#Metric 3 Percent Green Sunfish, Bluegill, Yellow Bullhead, Channel Catfish
Summary1.3 <- Summary1.3 %>% 
  mutate(CompGBYC = ifelse(CompGBYC<0.38, 0.38, CompGBYC))

                                                        
#Now to adjust the Upper threshold values for all 9 metrics.
#Metric 1 Percent Aligivore/Invertivore/Piscivore
Summary1.1 <- Summary1.1 %>% 
  mutate(CompAIP = ifelse(CompAIP>09.22, 9.22, CompAIP))

#Metric 2  Percent Anomaly
Summary1.2 <- Summary1.2 %>% 
  mutate(CompAnom = ifelse(CompAnom>0.66, 0.66, CompAnom))

#Metric 3 Percent Green Sunfish, Bluegill, Yellow Bullhead, Channel Catfish
Summary1.3 <- Summary1.3 %>% 
  mutate(CompGBYC = ifelse(CompGBYC>25.37, 25.37, CompGBYC))

#Metric 4 Percent Invertivores
Summary1.4 <- Summary1.4 %>% 
  mutate(CompI = ifelse(CompI>40, 40, CompI))

#Metric 5 Percent Top Piscivore/Carnivore
Summary1.5 <- Summary1.5 %>% 
  mutate(CompTP = ifelse(CompTP>2.8, 2.8, CompTP))

#Metric 6A Big watershed size   Number of Darter/Sculpin/Madtom species
Summary1.6A <- Summary1.6A %>% 
  mutate(BigWS_6A = ifelse(BigWS_6A>12, 12, BigWS_6A))

#Metric 7A Big Watershed size   Number of Lithophlic spawning Species
Summary1.7A <- Summary1.7A %>% 
  mutate(BigWS_7A = ifelse(BigWS_7A>26, 26, BigWS_7A))

#Metric 6B Small Watershed size  Number of Darter/Sculpin/Madtom species
Summary1.6B <- Summary1.6B %>% 
  mutate(SmWS_6B = ifelse(SmWS_6B>(4.909+(0.0091*StreamWatershedArea_sqkm)), (4.909+(0.0091*StreamWatershedArea_sqkm)), SmWS_6B))

#Metric 7B Small watershed size   Number of Lithophlic spawning Species
Summary1.7B <- Summary1.7B %>% 
  mutate(SmWS_7B = ifelse(SmWS_7B> (14.336+(0.0150*StreamWatershedArea_sqkm)), (14.336+(0.0150*StreamWatershedArea_sqkm)), SmWS_7B))



                                                        #######STEP 3#######

#Now we'll calculate final metric scores for each metric in the IBI.
#Metric 1 Percent Aligivore/Invertivore/Piscivore
Summary1.1 <- mutate(Summary1.1, MS1 = 10.24+(-1.11111*CompAIP))

#Metric 2  Percent with Anomaly
Summary1.2 <- mutate(Summary1.2, MS2 = 11.53+(-17.5439*CompAnom))

#Metric 3  Percent Green Sunfish, Bluegill, Yellow Bullhead, Channel Catfish
Summary1.3 <- mutate(Summary1.3, MS3 = 10.15+(-0.40016*CompGBYC))

#Metric 4  Percent Invertivores
Summary1.4 <- mutate(Summary1.4, MS4 = (0.25*CompI))

#Metric 5  Top Piscivore/Carnivore
Summary1.5 <- mutate(Summary1.5, MS5 = (3.571429*CompTP))

#Metric 6A  Big watershed size   Number of Darter/Sculpin/Madtom species
Summary1.6A <- mutate(Summary1.6A,MS6A = (0.833333*BigWS_6A))

#Metric 7A  Big Watershed size   Number of Lithophlic spawning Species
Summary1.7A <- mutate(Summary1.7A, MS7A = (0.384615*BigWS_7A))

#Metric 6B  Small Watershed size  Number of Darter/Sculpin/Madtom species
Summary1.6B <- mutate(Summary1.6B, MS6B = ((10/(4.909+(0.0091*StreamWatershedArea_sqkm))) * SmWS_6B))  

#Metric 7B  Small watershed size   Number of Lithophlic spawning Species
Summary1.7B <- mutate(Summary1.7B, MS7B = ((10/(14.336+(0.0150*StreamWatershedArea_sqkm))) * SmWS_7B))  

                                                        #######STEP 4#######

#Finally, we'll bind all of the metric scores to the same dataframe and sum them to come up with a final IBI score.
MSSummary<- Fish %>% 
  filter(!is.na(Tag)) %>%
  group_by(Season, LocationID, Tag) %>%
  summarise()

MSSummary <- cbind(MSSummary, MS1 = Summary1.1$MS1, MS2 = Summary1.2$MS2, MS3 = Summary1.3$MS3, MS4 = Summary1.4$MS4, MS5 = Summary1.5$MS5)
MSSummary = merge(MSSummary, Summary1.6A ,all = T)
MSSummary = merge(MSSummary, Summary1.7A ,all = T)
MSSummary = merge(MSSummary, Summary1.6B ,all = T)
MSSummary= merge(MSSummary, Summary1.7B ,all = T)

MSSummary[is.na(MSSummary)] <- 0

MSSummary <- MSSummary %>% 
  filter(!is.na(Tag)) %>%
  group_by(Season, LocationID, MS1, MS2, MS3, MS4, MS5, MS6A, MS7A, MS6B, MS7B) %>%
  summarise()

write.csv(MSSummary, "C:/HopesFiles/HTLN/AquaticShares/FishRscripts/OZAR_JM04_fish_MS_Summary.csv") #You will need to change the 
                                                                                                               #name and address accordingly.

Final_IBI_Summary <- MSSummary %>%
  group_by(Season, LocationID) %>%
  summarise(IBI = (MS1+MS2+MS3+MS4+MS5+MS6A+MS7A+MS6B+MS7B)*10/7) #sums all metric scores, multiplies by 10 and divides by the number of metrics, i.e. 7

Final_IBI_Summary <- Final_IBI_Summary %>% 
  mutate (Excellent = ifelse(IBI>=80,'Excellent', ''),
          Good = ifelse(IBI>=60 & IBI<80,'Good',''),
          Fair = ifelse(IBI>=40 & IBI<60,'Fair', ''),
          Poor = ifelse(IBI>=20 & IBI<40,'Poor', ''),
          Very_Poor = ifelse(IBI<20, 'Very Poor',''))
Final_IBI_Summary$IBIrating <-paste(Final_IBI_Summary$Excellent, Final_IBI_Summary$Good, Final_IBI_Summary$Fair, Final_IBI_Summary$Poor)

IBIScoreAndRating <-Final_IBI_Summary[,c(1,2,3,9)]

#Lastly we'll save this summary as .csv file so that we can load them into a new R script that we'll use to make various plots.
write.csv(IBIScoreAndRating, "C:/HopesFiles/HTLN/AquaticShares/FishRscripts/OZAR_JM04_fish_IBI.csv") #You will need to change the 
                                                                                                            #name and address accordingly.
