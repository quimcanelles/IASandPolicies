## Alienscenarios IAS-Management Modelling  ##

library(readxl); library(dplyr); library(ggplot2);library(corrplot);library(gridExtra); library(car); library(openxlsx)
#setwd("C:/Users/quimc/OneDrive - Universitat de Girona/AlienScenarios/Brian paper/Quim_v2")


#### 0. Data Loading ####

source("scripts_FINAL/funcs2.R")

#also check log relations for gdp, pop size and trade?
#do 3 sets of analyses, no log, log, and history as predictor
use_log=T 
history_pred=F	
only_B=T
# use_normalize=T
nm_log=""; nm_hp="";nm_B=""
if(use_log==T)
	nm_log="_log"
if(history_pred==T)
	nm_hp="_hist"
if(only_B==T)
	nm_B="_B"
nm_file="rand_effect_tradeAtoB"
	

## IAS Data#
#all vs C are totally different
all <- read.csv("Brian data_scripts/European_mainland_All.csv",stringsAsFactor=F); colnames(all)[1] = "Country"
ants <- read.csv("Brian data_scripts/European_mainland_Ants_Database.csv",stringsAsFactor=F); colnames(ants)[1] = "Country"
birds <- read.csv("Brian data_scripts/European_mainland_Birds_Database.csv",stringsAsFactor=F); colnames(birds)[1] = "Country"
herps <- read.csv("Brian data_scripts/European_mainland_Herps_Database.csv",stringsAsFactor=F); colnames(herps)[1] = "Country"
mammals <- read.csv("Brian data_scripts/European_mainland_Mammals_Database.csv",stringsAsFactor=F); colnames(mammals)[1] = "Country"
plants <- read.csv("Brian data_scripts/European_mainland_Plants_Database.csv",stringsAsFactor=F); colnames(plants)[1] = "Country"
spiders <- read.csv("Brian data_scripts/European_mainland_Spiders_Database.csv",stringsAsFactor=F); colnames(spiders)[1] = "Country"
taxon_list <- list(ants, birds, herps, mammals, plants, spiders)

## First sighting#
sight_data <- readRDS("dades/first_sightings_full.rds")
sight_data$Region[sight_data$Region=="Czech Republic"]="Czechia"

sight_data_IAS = sight_data %>% filter(PresentStatus %in% c("invasive","Invasive"))

#all <- readRDS("YearFirstInv_matrix.rds")
#all[all==0]=1

## Country-specific socioeconomic data#
country_data <- read.csv("Brian data_scripts/Country_data.csv",stringsAsFactor=F); colnames(country_data)[1] = "Country"
# country_data_Quim = read.csv("dades/WBData/CountryDataWBD.csv")

## Sampling effort #coming from Dowson 2017
Survey <- read_excel("dades/Dawson_etal_multitaxon_NEE.xlsx")
Survey[, c(24:28)] <- lapply(Survey[, c(24:28)], as.numeric)
Survey$Survey <- rowMeans(Survey[, c(24,26,27, 28)], na.rm = TRUE)
Survey$SurveyVert <- rowMeans(Survey[, c(26,27, 28)], na.rm = TRUE)
Survey2 <- as.data.frame(Survey)

## Country-specific management scores#
#manage_data <- read.csv("EU_managementscore.csv",stringsAsFactor=F)
manage_data <- read.csv("Brian data_scripts/EU_managementscore_NRP.csv",stringsAsFactor=F)
# get rid of this 
pos=which(names(manage_data) %in% c("X4.2.11.Declassification.system","X4.3.10.Criterion.B10","X4.7.5.Criterion.F.5"))
manage_data=manage_data[,-pos]

## Country distance (km)#
dist <- read.csv("Brian data_scripts/EU_dist.csv",stringsAsFactor=F); colnames(dist)[1] = "Country_A"

## Environmental distance#
env_dist <- read.csv("Brian data_scripts/EU_envdist.csv",stringsAsFactor=F); colnames(env_dist)[1] = "Country_A"
#env_dist <- readRDS("env_sim_MESS_post.rds")
### Dades Overlap #coming from A2.Overlap.R
# env_overlap = read.csv("dades/Overlap/DistMatrix_v2.csv") #Sense PCA, on potser hi ha correlació de dades
env_overlap = read.csv("dades/Overlap/DistMatrix_PCA_v2.csv") #Amb PCA, millor fer-ho així!
env_overlap$Country_A[env_overlap$Country_A=="Czech Republic"]="Czechia"
env_overlap$Country_B[env_overlap$Country_B=="Czech Republic"]="Czechia"
colnames(env_overlap)[3] = "Overlap"

## Comunity similarity#
com_sim <- read.csv("Brian data_scripts/EU_Community_Similarity.csv",stringsAsFactor=F); colnames(com_sim)[1] = "Country_A" #NOT OVERALL SP! COM SIM OF SHARED INVADERS!! Do not use as predictor!

#Collated Trade Data#
baci <- readRDS(file="Brian data_scripts/baci_1995to2018_array.rds")
#row export, column imports.
#logs

## Tourism ##
#Comes from Eurostats database https://ec.europa.eu/eurostat/databrowser/explore/all/transp?lang=en&subtheme=avia&display=list&sort=category&extractionId=AVIA_PAR
tourismpaired_df = read.csv("C:/Users/quimc/OneDrive - Universitat de Girona/AlienScenarios/StudyCases/dades/InputData/passengers_paired.csv",stringsAsFactor=F)
tourismpaired_df$CountryA[tourismpaired_df$CountryA=="Czech Republic"]="Czechia"
tourismpaired_df$CountryB[tourismpaired_df$CountryB=="Czech Republic"]="Czechia"

tourismpaired_df2 = tourismpaired_df%>%
  filter(year<=2018 & year>=1995)%>%
  group_by(CountryA, CountryB)%>%
  summarise(AirPassMean = mean(air_passengers, na.rm = TRUE))%>%
  mutate(AirPassMean = ifelse(is.na(AirPassMean) | is.nan(AirPassMean), 0, AirPassMean))%>%
  rename(Country_A = CountryA, Country_B = CountryB)

## Cluster classification#
cluster.df = read.csv("dades/Management/Cluster_Countries_Europe.csv")[,-1]



#### 1. Edit data and first calculations ####

##### Country and pair lists####
envc <- c(env_dist$Country_A, env_dist$Country_B)
envc <- unique(envc)
alldat_count_list <- c(rownames(baci)[which(rownames(baci) %in% manage_data$Name & rownames(baci) %in% envc)])
#alldat_count_list <- alldat_count_list[alldat_count_list != "Belgium"]

pairs <- combn(x=alldat_count_list, m=2, simplify=FALSE)
pairs <- data.frame(matrix(unlist(pairs), nrow=length(pairs), byrow=TRUE))
names(pairs) <- c("Country_A", "Country_B")
pairs$ID <- rownames(pairs)
pairs$pair1 <- paste(pairs$Country_A,"-",pairs$Country_B)
pairs$pair2 <- paste(pairs$Country_B,"-",pairs$Country_A)


##### PCA management ####
manage_data=manage_data[manage_data$Name %in% alldat_count_list,]
manage_data=manage_data[order(manage_data$Name),]
pos=ncol(manage_data)
manage2=apply(manage_data[,-c(1:2,(pos-2):pos)],2,scale)
pc=prcomp(manage2,scale=T)
#saveRDS(pc,"Europe_pc.rds")
#saveRDS(manage_data,"Europe_manage.rds")
eigen_data=as.data.frame(pc$x[,1:6])
eigen_loading=lapply(1:6,function(i){
x=pc$rotation[,i]
return(x[rev(order(abs(x)))][1:5])
})
#saveRDS(eigen_loading,"eigen_loading.rds")
#eigen_data[,1]=rowSums(manage_data[,c("X4.4.3.Criterion.C3","X4.8.6.Criterion.G.6","X4.2.8.Alert.list","X4.7.1.Criterion.F.1","X4.3.2.Criterion.B2")])
eigen_data$country=manage_data$Name



##### Fill invasion dates ####
all= all[all$Country %in% alldat_count_list,]
all=all[order(all$Country),]
all=all[,-2]
all[all==0]=NA
all_IAS=all
all[,-1]=fill_dates(all,sight_data)

all_IAS[,-1]=fill_dates(all,sight_data_IAS)
all_IAS[all_IAS==1]=NA



############################################################-
                    ### DATA ####
############################################################-


#### 2. Country level ####

#Ajuntar Country data, PCA data i management data
c_df <- country(country_data = country_data, eigen_data = eigen_data, manage_data = manage_data)
#Logaritmes
pos=which(names(c_df) %in% c("population","total_trade","surface_area","prot_area","total_land_bord","survey_effort"))
c_df[,pos]=log(c_df[,pos]+1)
#Estandaritzar
c_df <- normalize(data = c_df)
#nIAS
c_df=cbind(c_df,sp_num_country(all,c_df))
#Survey effort
c_df$survey_effort[is.na(c_df$survey_effort)]=mean(c_df$survey_effort,na.rm=T)
#Cluster #**!!no sé perquè no funciona merge o left_join!
cluster.df2 = cluster.df 
#cluster.df2 <- filter(cluster.df, Country != "Belgium")
colnames(cluster.df2)=c("country","ClusterPAMall","ClusterHC1all", "ClusterA","ClusterB","ClusterC","ClusterD","ClusterG")
c_df = cbind(c_df, cluster.df2[,c(2:7)]) #should be 2:8 but it is ok since we don't use ClusterG in the final analysis

# saveRDS(c_df, file = "scripts_FINAL/countrylevel_norm.rds")



#### 3. Undirectional paired analaysis ####

#3.1. Common species per country pair
all=all[all$Country %in% alldat_count_list,]
all_common=pairs
#all_common$common <- common(dataset = all)
all_common$common <- common2(dataset = all)
all_common$common1995<- common2(dataset = all,1995)
all_common$common2001<- common2(dataset = all,2001)
#all_common$commonfr<- common2(dataset = all,2)

#3.2. Paired predictors

pair_model <- pair_pred2(distance = dist, enviro_dist = env_overlap, communi_simi = com_sim, tourism=tourismpaired_df2, trade = baci)#env_orvelap from Quim's version

#Logarithms
pos=which(names(pair_model) %in% c("TradeAtoB","TradeBtoA","TotalPairTrade","phys_dist","shared_border","air_pass",
                                   "TradeAtoB_1995","TradeAtoB_1996","TradeAtoB_1997","TradeAtoB_1998","TradeAtoB_1999","TradeAtoB_2000","TradeAtoB_2001","TradeAtoB_2002","TradeAtoB_2003","TradeAtoB_2004","TradeAtoB_2005","TradeAtoB_2006",
                                   "TradeAtoB_2007","TradeAtoB_2008","TradeAtoB_2009","TradeAtoB_2010","TradeAtoB_2011","TradeAtoB_2012","TradeAtoB_2013","TradeAtoB_2014","TradeAtoB_2015","TradeAtoB_2016","TradeAtoB_2017","TradeAtoB_2018",
                                   "TradeBtoA_1995","TradeBtoA_1996","TradeBtoA_1997","TradeBtoA_1998","TradeBtoA_1999","TradeBtoA_2000","TradeBtoA_2001","TradeBtoA_2002","TradeBtoA_2003","TradeBtoA_2004","TradeBtoA_2005","TradeBtoA_2006",
                                   "TradeBtoA_2007","TradeBtoA_2008","TradeBtoA_2009","TradeBtoA_2010","TradeBtoA_2011","TradeBtoA_2012","TradeBtoA_2013","TradeBtoA_2014","TradeBtoA_2015","TradeBtoA_2016","TradeBtoA_2017","TradeBtoA_2018"))
pair_model[,pos]=log(pair_model[,pos]+1)

#Normalize
pair_model <- normalize(data = pair_model)

#Nodir_df
predictors_pair <- c("phys_dist", "shared_border", "overlap", "air_pass", "TotalPairTrade") # or "TradeAtoB"
predictors_count <- c("react_manage", "proact_manage", "total_manage","PC1","PC2","PC3","PC4", "PC5", "PC6", "surface_area", "pop_density", "prot_area", "total_land_bord", "total_import", "survey_effort") #consider that survey effort lacks many obs.

nodir_df <- model_data(species_data = all_common, country_model = c_df, predictors_count = predictors_count, pair_model = pair_model, predictors_pair = predictors_pair)
# saveRDS(nodir_df, file = "scripts_FINAL/undirect_norm.rds")



#### 4. Directional paired analaysis ####

#4.1. Common directional species
pair_model$sum_survey=nodir_df$survey_effort
sp_pairs=double_pairs(pair_model)
sp_pairs$sp_num <- common_direct(dataset = all)

for (year in 1995:2011) {
  # Crear les columnes per a l'any actual (amb la lletra "b" i sense especificar la lletra)
  sp_pairs[[paste0("sp_num_b", year)]] <- common_direct(dataset = all, year, "b")
  sp_pairs[[paste0("sp_num_a", year)]] <- common_direct(dataset = all, year)
  
  sp_pairs[[paste0("sp_num_r", year)]] <- sp_pairs[[paste0("sp_num_a", year)]] / sp_pairs[[paste0("sp_num_b", year)]]
}

# sp_pairs$sp_d1995=log((sp_pairs$sp_num1995+1)/(sp_pairs$sp_num_b+1))
#sp_pairs$sp_numd[sp_pairs$sp_num1995==0]=NA
# sp_pairs$sp_d2001=log((sp_pairs$sp_num2001+1)/(sp_pairs$sp_num_b+1))

#Logaritmes !!!!Is it doubled? Couse in common_direct() logarithms are also considered
# for (year in 1995:2011) {
#   column_names <- c(paste0("sp_num_b", year), paste0("sp_num_a", year))
#   sp_pairs[, column_names] <- log(sp_pairs[, column_names] + 1)
# }

# if(use_log==T)
# 	sp_pairs[,c("sp_num","sp_num_b","sp_num1995","sp_num2001")]=log(sp_pairs[,c("sp_num","sp_num_b","sp_num1995","sp_num2001")]+1)
#n of invasions in country pairs.
#remove it so that values before 1995 are not necessarily zero. Instead, include existing options, and for ones that are unlisted, assume they are before 1995. 

#4.2. Directional predictors
predictors_count <- c("react_manage", "proact_manage", "total_manage","PC1","PC2","PC3", "surface_area", "pop_density", "prot_area", "n_neighb_count","total_land_bord", "total_import", "survey_effort")

#Predictors: directionality now matters. Instead of the inclusion of the mean of e.g. Trade i-j, include trade i, trade j
#need to double sources and destinations as predictors, since each now matters 
dir_df <- direct_pairs_dat(sp_pairs, predictors_count, c_df)

#4.3. Add Cluster
dir_df$ClusterPAM_all_diff = pair_predClust2(dir_df, cluster.df, "ClusterPAM_all")
dir_df$ClusterA_diff = pair_predClust2(dir_df, cluster.df, "Cluster_A")
dir_df$ClusterB_diff = pair_predClust2(dir_df, cluster.df, "Cluster_B")
dir_df$ClusterC_diff = pair_predClust2(dir_df, cluster.df, "Cluster_C")
dir_df$ClusterD_diff = pair_predClust2(dir_df, cluster.df, "Cluster_D")
dir_df$ClusterG_diff = pair_predClust2(dir_df, cluster.df, "Cluster_G")

cluster.df2 = cluster.df; colnames(cluster.df2)=c("Country_B","ClusterPAMall_countryB", "ClusterHC1all_countryB","ClusterA_countryB","ClusterB_countryB","ClusterC_countryB","ClusterD_countryB","ClusterG_countryB")
dir_df=merge(dir_df, cluster.df2, by="Country_B")

#saveRDS(dir_df,"scripts_FINAL/directed_norm.rds")



############################################################-
                    ### MODELS ####
############################################################-

#### 5. Model CountryLevel ####
#Tot l'apartat 5 s'ha d'acabar
c_df <- readRDS("scripts_FINAL/countrylevel_norm.rds")
curdat=c_df
c_df <- c_df[ , !duplicated(names(c_df))] # Eliminar les columnes duplicades


#Normality
create_density_qqplot(curdat, "pop_density")

###Correlation
cor_matrix <- round(cor(na.omit(curdat[, c("n_neighb_count", "total_land_bord", "total_import","total_manage",
                                           "survey_effort","surface_area", "pop_density", "prot_area")])),3)
corrplot(cor_matrix, method = "color")
#! n_neig_count and total_land_border are correlated. We remove the first one

###VIF
#Total invasion
model <- lm(sp_num ~ total_land_bord + total_import + total_manage + survey_effort + #n_neighb_count
              surface_area + pop_density + prot_area, data = curdat)

vif(model)

#Rate Change
model <- lm(sp_num1995 ~ total_land_bord + total_import + total_manage + survey_effort + #n_neighb_count
              surface_area + pop_density + prot_area + sp_num_b, data = curdat)

vif(model)



##### 5.1. Model Total management ####
nm=c("total_manage", "surface_area", "population", "prot_area", "n_neighb_count","total_land_bord","survey_effort","total_trade")

#Total invasion
y = "sp_num"
predictors_pair = c("total_land_bord", "total_import","total_manage",
                    "survey_effort","surface_area", "pop_density","prot_area")
predictors_cat = NULL

mod1 = glm.fn(dataframe=curdat, y=y, predictors_cat = NULL, predictors_pair=predictors_pair, name="CL_TotalInv");mod1



#Recent invasion
y = "sp_num1995"
predictors_pair = c("total_land_bord", "total_import","total_manage",
                    "survey_effort","surface_area", "pop_density","prot_area")
predictors_cat=NULL

mod2 = glm.fn(dataframe=curdat, y=y, predictors_cat=NULL, predictors_pair=predictors_pair, name="CL_RecentInv");mod2


#Rate change
y = "sp_num1995"
predictors_pair = c("total_land_bord", "total_import","total_manage","sp_num_b",
                    "survey_effort","surface_area", "pop_density","prot_area")
predictors_cat=NULL

mod3 = glm.fn(dataframe=curdat, y=y, predictors_cat=NULL, predictors_pair=predictors_pair, name="CL_RateChange");mod3


#Rate change + cluster
y = "sp_num1995"
predictors_pair = c("total_land_bord", "total_import","sp_num_b",
                    "survey_effort","surface_area", "pop_density","prot_area")
predictors_cat1 = c("ClusterA","ClusterB","ClusterC","ClusterD","ClusterG" )

mod4 = glm.fn(dataframe=curdat, y=y, predictors_cat=predictors_cat1, predictors_pair=predictors_pair, name="CL_RateChange+Clust");mod4





#### 6. Model directional ####
dir_df <- readRDS("scripts_FINAL/directed_norm.rds")
curdat=dir_df
 curdat <- dir_df[!(dir_df$Country_B %in% c("Cyprus", "Ireland")), ] #'cause they are outliers for the "prot_area" variable

##### 6.0. Correlation and VIF ####
#Normality
create_density_qqplot(curdat, "air_pass")

###Correlation
cor_matrix <- round(cor(na.omit(curdat[, c("phys_dist", "shared_border", "overlap", "TradeAtoB","total_manage_B", "air_pass",
                                                 "sum_survey","surface_area_B", "pop_density_B", "prot_area_B")])),3)
corrplot(cor_matrix, method = "color")
#we dismiss shared_border since phys_dist and shared_border are highly correlated and shared_border has no normality

###VIF
#Total invasion
model <- lm(sp_num ~ phys_dist+overlap+TradeAtoB+air_pass+#shared_border+
              total_manage_B+sum_survey+surface_area_B+pop_density_B+prot_area_B, data = curdat)
vif(model)

#Rate Change
model <- lm(sp_num_a1995 ~ phys_dist+overlap+TradeAtoB+sp_num_b1995+air_pass+#shared_border+
              total_manage_B+sum_survey+surface_area_B+pop_density_B+prot_area_B, data = curdat)
vif(model)



##### 6.1. Model Total management ####

#Historical invasion
yn = "sp_num_b1995"
predictors_pair <- c("phys_dist", "overlap", "TradeAtoB","sum_survey","air_pass") #"shared_border"
nm <- c("total_manage_B","surface_area_B", "pop_density_B", "prot_area_B") #"surface_area"

mod1=run_model(y=yn, predictors_count=nm, predictors_pair=predictors_pair, name="HistoricalInvasion",paired=T); mod1

#Historical invasion + clust
yn = "sp_num_b1995"
predictors_pair <- c("phys_dist", "overlap", "TradeAtoB","sum_survey","air_pass") #"shared_border"
nm <- c("surface_area_B", "pop_density_B", "prot_area_B",
        "ClusterB_countryB","ClusterC_countryB","ClusterD_countryB") #"surface_area"
mod2=run_model(y=yn, predictors_count=nm, predictors_pair=predictors_pair, name="HistoricalInvasionClust",paired=T); mod2


#Total invasion
yn = "sp_num"
predictors_pair <- c("phys_dist", "overlap", "TradeAtoB","sum_survey","air_pass") #"shared_border"
nm <- c("total_manage_B","surface_area_B", "pop_density_B", "prot_area_B") #"surface_area"

mod10=run_model(y=yn, predictors_count=nm, predictors_pair=predictors_pair, name="TotalInvasion",paired=T); mod10

#Total invasion + clust
yn = "sp_num"
predictors_pair <- c("phys_dist", "overlap", "TradeAtoB","sum_survey","air_pass") #"shared_border"
nm <- c("surface_area_B", "pop_density_B", "prot_area_B",
        "ClusterB_countryB","ClusterC_countryB","ClusterD_countryB") #"surface_area"
mod11=run_model(y=yn, predictors_count=nm, predictors_pair=predictors_pair,name="TotalInvasionClust",paired=T); mod11


#Recent invasion
yn = "sp_num_a1995"
predictors_pair <- c("phys_dist", "overlap", "TradeAtoB","sum_survey","air_pass") #"shared_border"
nm <- c("total_manage_B","surface_area_B", "pop_density_B", "prot_area_B") #"surface_area"

mod20=run_model(y=yn, predictors_count=nm, predictors_pair=predictors_pair, name="RecentInvasion1995",paired=T); mod20
#mod21=run_model(y="sp_num_a2003", predictors_count=nm, name="RecentInvasion2003",paired=T); mod21

#Recent invasion + clust
yn = "sp_num_a1995"
predictors_pair <- c("phys_dist", "overlap", "TradeAtoB","sum_survey","air_pass") #"shared_border"
nm <- c("surface_area_B", "pop_density_B", "prot_area_B",
        "ClusterB_countryB","ClusterC_countryB","ClusterD_countryB") #"surface_area"
mod21=run_model(y=yn, predictors_count=nm, predictors_pair=predictors_pair, name="RecentInvasionClust",paired=T); mod21


#Rate change
yn = "sp_num_a1995"
predictors_pair <- c("phys_dist", "overlap", "TradeAtoB","sum_survey","air_pass") #"shared_border"
nm <- c("total_manage_B","surface_area_B", "pop_density_B", "prot_area_B","sp_num_b1995") #"surface_area"

mod30=run_model(y=yn, predictors_count=nm, predictors_pair=predictors_pair, name="RateChange1995",paired=T); mod30
#mod30=run_model(y="sp_num_a2003", predictors_count=c(nm[nm!="sp_num_b1995"],"sp_num_b2003"), name="RateChange2003",paired=T); mod30

#Rate change + Clust
yn = "sp_num_a1995"
predictors_pair <- c("phys_dist", "overlap", "TradeAtoB","sum_survey","air_pass") #"shared_border"
nm <- c("surface_area_B", "pop_density_B", "prot_area_B","sp_num_b1995",
        "ClusterB_countryB","ClusterC_countryB","ClusterD_countryB") #"surface_area"

mod31=run_model(y=yn, predictors_count=nm, predictors_pair=predictors_pair, name="RateChange1995Clust",paired=T); mod31
#mod40=run_model(y="sp_num_a2003", predictors_count=c(nm[nm!="sp_num_b1995"],"sp_num_b2003"), name="RateChange2003",paired=T); mod40


#Save
mod_all=bind_rows(mod1, mod2, mod10, mod11, mod20, mod21, mod30, mod31)
write.xlsx(mod_all, "scripts_FINAL/OutputModels.xlsx",  rowNames = T)
saveRDS(mod_all,"scripts_FINAL/OutputModels.rds")





##### 6.2. Model Total management 1995-2008 ####
#Historical invasion
yn <- "sp_num_b1995"
predictors_pair <- c("phys_dist", "overlap", "sum_survey","TradeAtoB","air_pass")
nm <- c("total_manage_B", "surface_area_B", "pop_density_B", "prot_area_B")
years <- 1995:2008

results <- list()
for (year in years) {
  yn_year <- paste0("sp_num_b", year)
  mod <- run_model(y = yn_year, predictors_count = nm, predictors_pair = predictors_pair, name = paste0("HistoricalInvasion", year), paired = TRUE)#c(predictors_pair,paste0("TradeAtoB_",year))
  results[[as.character(year)]] <- mod
}


#Historical invasion + clust
yn <- "sp_num_b1995"
predictors_pair <- c("phys_dist", "overlap", "TradeAtoB", "sum_survey","air_pass")
nm <- c("surface_area_B", "pop_density_B", "prot_area_B","ClusterB_countryB","ClusterC_countryB","ClusterD_countryB") #"surface_area"
years <- 1995:2008

results1 <- list()
for (year in years) {
  yn_year <- paste0("sp_num_b", year)
  mod <- run_model(y = yn_year, predictors_count = nm, predictors_pair = predictors_pair, name = paste0("HistoricalInvasionClust", year), paired = TRUE)
  results1[[as.character(year)]] <- mod
}


#Recent invasion
yn <- "sp_num_a1995"
predictors_pair <- c("phys_dist", "overlap", "TradeAtoB", "sum_survey","air_pass")
nm <- c("total_manage_B", "surface_area_B", "pop_density_B", "prot_area_B")
years <- 1995:2008

results2 <- list()
for (year in years) {
  yn_year <- paste0("sp_num_a", year)
  mod <- run_model(y = yn_year, predictors_count = nm, predictors_pair = predictors_pair, name = paste0("RecentInvasion", year), paired = TRUE)
  results2[[as.character(year)]] <- mod
}

#Recent invasion + clust
yn <- "sp_num_a1995"
predictors_pair <- c("phys_dist", "overlap", "TradeAtoB", "sum_survey","air_pass")
nm <- c("surface_area_B", "pop_density_B", "prot_area_B","ClusterB_countryB","ClusterC_countryB","ClusterD_countryB") #"surface_area"
years <- 1995:2008

results3 <- list()
for (year in years) {
  yn_year <- paste0("sp_num_a", year)
  mod <- run_model(y = yn_year, predictors_count = nm, predictors_pair = predictors_pair, name = paste0("RecentInvasionClust", year), paired = TRUE)
  results3[[as.character(year)]] <- mod
}


#Rate change
yn <- "sp_num_a1995"
predictors_pair <- c("phys_dist", "overlap", "TradeAtoB", "sum_survey","air_pass")
nm <- c("sp_num_b1995","total_manage_B", "surface_area_B", "pop_density_B", "prot_area_B")
years <- 1995:2008

results4 <- list()
for (year in years) {
  yn_year <- paste0("sp_num_a", year)
  mod <- run_model(y = yn_year, predictors_count = nm, predictors_pair = predictors_pair, name = paste0("RateChange", year), paired = TRUE)
  results4[[as.character(year)]] <- mod
}


#Rate change clust
yn <- "sp_num_a1995"
predictors_pair <- c("phys_dist", "overlap", "TradeAtoB", "sum_survey")
nm <- c("sp_num_b1995","surface_area_B", "pop_density_B", "prot_area_B","ClusterB_countryB","ClusterC_countryB","ClusterD_countryB") #"surface_area"
years <- 1995:2008

results5 <- list()
for (year in years) {
  yn_year <- paste0("sp_num_a", year)
  mod <- run_model(y = yn_year, predictors_count = nm, predictors_pair = predictors_pair, name = paste0("RateChangeClust", year), paired = TRUE)
  results5[[as.character(year)]] <- mod
}

#Save
llistes <- list(results, results1, results2, results3, results4, results5)
wb <- createWorkbook()
noms_llistes <- c("HistoricalInvasion", "HistoricalInvasion+Clust", "RecentInvasion", "RecentInvasion+Clust", "RateChange","RateChange+Clust")

for (i in seq_along(llistes)) {
  df <- data.frame(RowNames = rownames(llistes[[i]]$'1995'), llistes[[i]], row.names = NULL)
  
  addWorksheet(wb, sheetName = noms_llistes[i])
  writeData(wb, sheet = i, x = df)
}

saveWorkbook(wb, file = "scripts_FINAL/models1995-2008.xlsx", overwrite = TRUE)
saveRDS(llistes, "scripts_FINAL/models1995-2008.rds")



############################################################-
### PLOTS ####
############################################################-


