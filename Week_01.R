# Every individual file must have the same naming convention it must go yourname_licorID_date_genotype_rep
# for example, I would do ali_K02_220925_wt_3


# Extracting info from licor data files
# Before using this script, make sure to manually add the correct leaf area (s parameter)
# and then save all of the files as .csv format
# then you need to make a folder that has all of your .csv files in one folder, and this folder can contain no other files


# rm(list=ls())


library(tidyverse)
library(plantecophys)

extracted_data <- NULL
setwd("~/Documents/PhD year 1/Development study/LiCor Data/Week 1 csv") # add the directory name here. Directory must contain csv files with licor data, and nothing else

# length(list.files())

for(i in 1:length(list.files())){
  
  print(i)
  
  
  dd <- read.csv(list.files()[i], skip = 12)[-c(2,17,18),]
  
  
  # You may need to tweek this a bit, but it is essentially getting the info about the leaf (genotype, rep, licor etc) from the title of the file
  licor <- unlist(strsplit(list.files()[i],'_'))[1]
  date <- unlist(strsplit(list.files()[i],'_'))[2]
  genotype <- unlist(strsplit(list.files()[i],'_'))[3]
  leaf_no <- unlist(strsplit(unlist(strsplit(list.files()[i],'_'))[4],'')) [2]
  colnames(dd) <- dd[1,]
  
  dd <- dd[-1,]
  
  row.names(dd) <- NULL
  
  
  # extract the parameters you want here
  # First, this bit turns the cols to a numeric 'class'
  # If you want to extract additional columns from the licor data sheet, just add them here in the same format - i.e. dd$X <- as.numeric(dd$X)
  
  dd$Ca <- as.numeric(dd$Ca)
  dd$Ci <- as.numeric(dd$Ci)
  dd$A <- as.numeric(dd$A)
  dd$gs <- as.numeric(dd$gs)
  dd$E<-as.numeric(dd$E)
  dd$Time<-as.numeric(dd$elapsed)
  dd$light<-as.numeric(dd$Qabs_fs)
  dd$efficiency<-as.numeric(dd$PhiPS2)
  dd$temp<-as.numeric(dd$Tleaf)
  
  
  # Then this bit selects the columns that you want.   
  # Then also add the additional columns you want to include below here as well
  
  dd <- dd[,c(which(colnames(dd) == 'Ci') ,
              which(colnames(dd) == 'A'),
              which(colnames(dd) == 'Ca'),
              which(colnames(dd) == 'gs'),
              which(colnames(dd) == 'E'),
              which (colnames (dd) == 'elapsed'),
              which(colnames(dd)=='Qabs_fs'),
              which(colnames(dd) == 'PhiPS2'),
              which(colnames(dd) == "Tleaf")
              
  )
  ]
  
  dd$licor <-  licor
  dd$date <- date
  dd$genotype <- genotype
  dd$leaf_no <- leaf_no
  
  dd <- as.data.frame(dd)
  
  extracted_data <- rbind(extracted_data, dd)
  
  rm(dd)
  rm(licor)
  rm(date)
  rm(genotype)
  rm(leaf_no)
  
}  
colnames(extracted_data)
view(extracted_data)
L1<-extracted_data%>%
  subset(leaf_no == "1")
L3<-extracted_data%>%
  subset(leaf_no == "3")
L4<-extracted_data%>%
  subset(leaf_no == "4")
L5<-extracted_data%>%
  subset(leaf_no == "5")
L6<-extracted_data%>%
  subset(leaf_no == "6")
ggplot(F_04, aes(Ci, A, colour = leaf_no))+
  geom_point()+
  labs(title = "A/Ci F_04", x="Internal CO2 concentration (µmol mol-¹)", y = "CO2 assimilation (µmol m-² s-¹)")

ggplot(F_11, aes(Ci, A, colour = leaf_no))+
  geom_point()+
  labs(title = "A/Ci F_11", x="Internal CO2 concentration (µmol mol-¹)", y = "CO2 assimilation (µmol m-² s-¹)")

ggplot(extracted_data, aes(Ci, A, colour = leaf_no))+
  geom_point()+
  labs(title = "A/Ci curve all leaf ages", x="Internal CO2 concentration (µmol mol-¹)", y = "CO2 assimilation (µmol m-² s-¹)")

ggplot(L1, aes(Ci, A, colour = genotype))+
  geom_point()+
  labs(title = "A/Ci curve leaf pair 1", x="Internal CO2 concentration (µmol mol-¹)", y = "CO2 assimilation (µmol m-² s-¹)")

ggplot(L3, aes(Ci, A, colour = genotype))+
  geom_point()+
  labs(title = "A/Ci curve leaf 3", x="Internal CO2 concentration (µmol mol-¹)", y = "CO2 assimilation (µmol m-² s-¹)")

ggplot(L4, aes(Ci, A, colour = genotype))+
  geom_point()+
  labs(title = "A/Ci curve leaf 4", x="Internal CO2 concentration (µmol mol-¹)", y = "CO2 assimilation (µmol m-² s-¹)")

ggplot(L5, aes(Ci, A))+
  geom_point()+
  labs(title = "A/Ci curve leaf 5", x="Internal CO2 concentration (µmol mol-¹)", y = "CO2 assimilation (µmol m-² s-¹)")

ggplot(L6, aes(Ci, A))+
  geom_point()+
  labs(title = "A/Ci curve leaf 6", x="Internal CO2 concentration (µmol mol-¹)", y = "CO2 assimilation (µmol m-² s-¹)")

# This should give you one big data frame that contains all of your licor data.

# This is a better place to then start analysing / visualising the data. 

# just add the traits that you want to inside the script, and it will grab them when running the loop
Fit_curve_L1<-L1%>%
  rename(PARi = Qabs_fs)%>%
  rename(Photo = A)%>%
  mutate(Tleaf = as.numeric(Tleaf))%>%
  mutate(PARi = as.numeric(PARi))%>%
  select(Ci, Photo,Tleaf, PARi)
fit_L1<-fitaci(Fit_curve_L1, fitmethod = "bilinear",Tcorrect = FALSE, alpha = 0.6103208)
fit_L1
L1_cos<-coef(fit_L1)
plot(fit_L1)

Fit_curve_L3<-L3%>%
  rename(PARi = Qabs_fs)%>%
  rename(Photo = A)%>%
  mutate(Tleaf = as.numeric(Tleaf))%>%
  mutate(PARi = as.numeric(PARi))%>%
  select(Ci, Photo,Tleaf, PARi)
fit_L3<-fitaci(Fit_curve_L3, fitmethod = "bilinear",Tcorrect = FALSE, alpha = 0.6103208)
fit_L3
L3_cos<-coef(fit_L3)
plot(fit_L3)

Fit_curve_L4<-L4%>%
  rename(PARi = Qabs_fs)%>%
  rename(Photo = A)%>%
  mutate(Tleaf = as.numeric(Tleaf))%>%
  mutate(PARi = as.numeric(PARi))%>%
  select(Ci, Photo,Tleaf, PARi)
fit_L4<-fitaci(Fit_curve_L4, fitmethod = "bilinear",Tcorrect = FALSE, alpha = 0.6103208)
fit_L4
L4_cos<-coef(fit_L4)
plot(fit_L4)

Fit_curve_L5<-L5%>%
  rename(PARi = Qabs_fs)%>%
  rename(Photo = A)%>%
  mutate(Tleaf = as.numeric(Tleaf))%>%
  mutate(PARi = as.numeric(PARi))%>%
  select(Ci, Photo,Tleaf, PARi)
fit_L5<-fitaci(Fit_curve_L5, fitmethod = "bilinear",Tcorrect = FALSE, alpha = 0.6103208)
fit_L5
L5_cos<-coef(fit_L5)
plot(fit_L5)

Fit_curve_L6<-L6%>%
  rename(PARi = Qabs_fs)%>%
  rename(Photo = A)%>%
  mutate(Tleaf = as.numeric(Tleaf))%>%
  mutate(PARi = as.numeric(PARi))%>%
  select(Ci, Photo,Tleaf, PARi)
fit_L6<-fitaci(Fit_curve_L5, fitmethod = "bilinear",Tcorrect = FALSE, alpha = 0.6103208)
fit_L6
L6_cos<-coef(fit_L6)
plot(fit_L6)

L1_cos
L3_cos
L4_cos
L5_cos
L6_cos





