#scp *.R rebas:~/main/brian/McGill/misc_projects/invasion_scenarios/Europe/management
#Calculate # of common species between all countries (start with all species)
common2<-function(dataset,date_t=0,bef_aft="a")
{
    tmp_data=as.matrix(dataset[,-1])
    pos=tapply(1:nrow(dataset), dataset$Country, function(x){return(x)})
    pairs$posA=pos[as.character(pairs$Country_A)]
    pairs$posB=pos[as.character(pairs$Country_B)]
    if(date_t>0)
    {
    	#anything before date, set to zero. later add numbers. If one not invaded, is NA already. If either is after date, value <>0. If both before, value is zero. If still zero, set to NA. 
    	if(bef_aft=="a")
    		tmp_data[tmp_data<date_t]=0
    	else
    		tmp_data[tmp_data>=date_t]=NA

    }



    tmp=by(pairs,pairs$Country_A,function(x){
    	if(nrow(x)>1)
    		return(sweep(tmp_data[x$posB,],2, tmp_data[x$posA[1],],"+"))
    return(tmp_data[x$posB,]+tmp_data[x$posA[1],])
	})
    tmp1=do.call(rbind,tmp)
    tmp1[tmp1==0]=NA
    tmp2=apply(tmp1,1,function(x){length(which(!is.na(x)))})
    #check to see if want to exclude dates: want to keep numbers if at least one invasion occurred after date, so need to keep numbers before that too. So, again, can add, - NA + whatever is NA. 0+# is #. 0+0 is 0, and can exclude. 
    if(use_log==T)
    	return(log(tmp2+1))
    return(tmp2)	
}



#Merge country-wide data.
country <- function(country_data, manage_data, eigen_data)
  {
    newdat1 <- manage_data[which(manage_data$Name %in% alldat_count_list), c("Name", "Reactive.Score", "Proactive.Score", "TOTAL")]

    newdat1=newdat1[order(newdat1$Name),]
    newdat2 <- country_data[which(country_data$Country %in% alldat_count_list), c("Country","Population_2019", "Urban_population_2019", "Surface_area..km.", "Density_2019", "GDP_2019", "Protected__area_._2018", "Neighbouring_countries", "Km_land_borders", "Import_goods.93.18.", "Export_goods.93.18.", "Total_trade", "Yearly_values", "Mainland_All", "Mainland_Plants", "Mainland_Ants", "Mainland_Spiders", "Mainland_Herpetofauna", "Mainland_Birds", "Mainland_Mammals", "mean_110_plants", "mean_110_amphs", "mean_110_mammals", "mean_110_birds", "X.Survey")]
    newdat2 <- newdat2[match(newdat1$Name, newdat2$Country), ]

    newdat3 <- eigen_data[which(eigen_data$country %in% alldat_count_list), c("country", "PC1", "PC2", "PC3", "PC4", "PC5", "PC6")]
    newdat3 <- newdat3[match(newdat2$Country, newdat3$country), ]
    
    newdat <- cbind(newdat1, newdat3, newdat2)
    newdat <- newdat[, c("Reactive.Score", "Proactive.Score", "TOTAL", "PC1", "PC2", "PC3", "PC4", "PC5", "PC6", "Country", "Population_2019", "Urban_population_2019", "Surface_area..km.", "Density_2019", "GDP_2019", "Protected__area_._2018", "Neighbouring_countries", "Km_land_borders", "Import_goods.93.18.", "Export_goods.93.18.", "Total_trade", "Yearly_values", "Mainland_All", "Mainland_Plants", "Mainland_Ants", "Mainland_Spiders", "Mainland_Herpetofauna", "Mainland_Birds", "Mainland_Mammals", "mean_110_plants", "mean_110_amphs", "mean_110_mammals", "mean_110_birds", "X.Survey")]

    names(newdat) <- c("react_manage", "proact_manage", "total_manage", "PC1", "PC2", "PC3", "PC4", "PC5", "PC6", "country", "population", "urban_pop", "surface_area", "pop_density", "gdp", "prot_area", "n_neighb_count", "total_land_bord", "total_import", "total_export", "total_trade", "yearly_total_trade", "ias_all_mainland", "ias_plants_mainland", "ias_ants_mainland", "ias_spiders_mainland", "ias_herps_mainlain", "ias_birds_mainland", "ias_mammals_mainland","surv_eff_plants", "surv_eff_amphib", "surv_eff_mammals", "surv_eff_birds", "survey_effort")

    return(newdat)
  }
  sp_num_country<-function(all,country)
  {
      sp_num= apply(all[,-1],1, function(x){return(length(which(!is.na(x))))})
      sp_num_b= apply(all[,-1],1, function(x){return(length(which(x<1995)))})
    sp_num1995= apply(all[,-1],1, function(x){return(length(which(x>=1995)))})
    sp_num2001= apply(all[,-1],1, function(x){return(length(which(x>=2001)))})
    sp_d1995=log((sp_num1995+1)/(sp_num_b+1))
    sp_d2001=log((sp_num2001+1)/(sp_num_b+1))
    newdat3=data.frame(country=all$Country, sp_num,sp_num_b,sp_num1995,sp_num2001, sp_d1995, sp_d2001)
    newdat3<-newdat3[match(country$country,newdat3$country),]
    if(use_log==T)
    	newdat3[,c("sp_num","sp_num_b","sp_num1995","sp_num2001")]= log(newdat3[,c("sp_num","sp_num_b","sp_num1995","sp_num2001")]+1)

    return(newdat3)
  }

#Merge paired data.
  pair_pred <- function(distance, enviro_dist, communi_simi, trade)
  {
    #    newdat1 <- enviro_dist[ ,c("Country_A", "Country_B", "mean_mostdiff", "mean_all", "propneg_mostdiff", "propneg_all")]
    newdat1 <- enviro_dist[ ,c("Country_A", "Country_B", "Overlap")]
    newdat1$pair <- paste(newdat1$Country_A,"-",newdat1$Country_B)
    newdat1 <- newdat1[which(newdat1$pair %in% pairs$pair1 | newdat1$pair %in% pairs$pair2), ]
    
    
    if (length(which(newdat1$pair %in% pairs$pair2)) > 0)
    {
      newdat1$pair <- pairs$pair1[match(newdat1$pair, pairs$pair2)]
      newdat1$pair[is.na(newdat1$pair)] <- sapply(which(is.na(newdat1$pair)), FUN = function(x)paste(newdat1$Country_A[x],"-",newdat1$Country_B[x]), simplify = TRUE)
    }
    
    newdat2 <- distance[,]
    pos <- duplicated(t(apply(newdat2[,c("Country_A", "Country_B")], 1, sort)))
    newdat2 <- newdat2[pos, ]
    newdat2$pair <- paste(newdat2$Country_A,"-",newdat2$Country_B)
    newdat2 <- newdat2[which(newdat2$pair %in% pairs$pair1 | newdat2$pair %in% pairs$pair2), ]
    if (length(which(newdat2$pair %in% pairs$pair2)) > 0)
    {
      newdat2$pair <- pairs$pair1[match(newdat2$pair, pairs$pair2)]
      newdat2$pair[is.na(newdat2$pair)] <- sapply(which(is.na(newdat2$pair)), FUN = function(x)paste(newdat2$Country_A[x],"-",newdat2$Country_B[x]), simplify = TRUE)
    }
    newdat2 <- newdat2[match(newdat1$pair, newdat2$pair), c("Distance_km", "Shared_km")]
    
    newdat3 <- communi_simi[, c("Country_A", "Country_B", "Mainland_all", "Mainland_plants", "Mainland_invertebrates", "Mainland_vertebrates")]
    pos2 <- duplicated(t(apply(newdat3[,c("Country_A", "Country_B")], 1, sort)))
    newdat3 <- newdat3[pos2, ]
    newdat3$pair <- paste(newdat3$Country_A,"-",newdat3$Country_B)
    newdat3 <- newdat3[which(newdat3$pair %in% pairs$pair1 | newdat3$pair %in% pairs$pair2), ]
    if (length(which(newdat3$pair %in% pairs$pair2)) > 0)
    {
      newdat3$pair <- pairs$pair1[match(newdat3$pair, pairs$pair2)]
      newdat3$pair[is.na(newdat3$pair)] <- sapply(which(is.na(newdat3$pair)), FUN = function(x)paste(newdat3$Country_A[x],"-",newdat3$Country_B[x]), simplify = TRUE)
    }
    newdat3 <- newdat3[match(newdat1$pair, newdat3$pair), c("Mainland_all", "Mainland_plants", "Mainland_invertebrates", "Mainland_vertebrates")]
    
    newdat4 <- newdat1[,c("Country_A", "Country_B", "pair")]
    sub_trade1 <- trade[which(rownames(trade) %in% alldat_count_list), which(colnames(trade) %in% alldat_count_list), ]
    #mean_trade <- apply(sub_trade1, c(1,2), mean)
    sum_trade <- apply(sub_trade1, c(1,2), sum)
    
    AtoB <- function(X)
    {
      #value <- mean_trade[newdat4$Country_A[X], newdat4$Country_B[X]]
      value <- sum_trade[newdat4$Country_A[X], newdat4$Country_B[X]]
      return(value)
    }
    
    BtoA <- function(X)
    {
      #value <- mean_trade[newdat4$Country_B[X], newdat4$Country_A[X]]
      value <- sum_trade[newdat4$Country_B[X], newdat4$Country_A[X]]
      return(value)
    }
    
    newdat4$TradeAtoB <- as.numeric(lapply(X = 1:nrow(newdat4), FUN=AtoB))
    newdat4$TradeBtoA <- as.numeric(lapply(X = 1:nrow(newdat4), FUN=BtoA))
    newdat4$TotalPairTrade <- newdat4$TradeAtoB + newdat4$TradeBtoA
    
    newdat4 <- newdat4[match(newdat1$pair, newdat4$pair), c("TradeAtoB", "TradeBtoA", "TotalPairTrade")]
    
    newdat <- cbind(newdat1, newdat2, newdat3, newdat4)
    #    newdat <- newdat[, c("Country_A","Country_B", "pair", "Distance_km", "Shared_km", "mean_mostdiff", "mean_all", "propneg_mostdiff", "propneg_all", "Mainland_all", "Mainland_plants", "Mainland_invertebrates", "Mainland_vertebrates", "TradeAtoB", "TradeBtoA", "TotalPairTrade")]
    #    names(newdat) <- c("Country_A","Country_B", "pair", "phys_dist", "shared_border", "meancelldifference_largest", "meancelldifference_all", "proportdifferent_largest", "proportdifferent_all", "ias_all_comm_sim", "ias_plants_comm_sim", "ias_inverts_comm_sim", "ias_vertebr_comm_sim", "TradeAtoB", "TradeBtoA", "TotalPairTrade")
    
    newdat <- newdat[, c("Country_A","Country_B", "pair", "Distance_km", "Shared_km", "Overlap", "Mainland_all", "Mainland_plants", "Mainland_invertebrates", "Mainland_vertebrates", "TradeAtoB", "TradeBtoA", "TotalPairTrade")]
    names(newdat) <- c("Country_A","Country_B", "pair", "phys_dist", "shared_border", "overlap", "ias_all_comm_sim", "ias_plants_comm_sim", "ias_inverts_comm_sim", "ias_vertebr_comm_sim", "TradeAtoB", "TradeBtoA", "TotalPairTrade")
    newdat=newdat[order(newdat$Country_A,newdat$Country_B),]
    
    return(newdat)
  }
  
  
#Normalize predictors.
normalize <- function(data)
  {
    norm_data <- data[, unlist(lapply(data, is.numeric))]
    norm_val <- scale(norm_data, center = TRUE, scale = TRUE)
    norm_data[] <- norm_val

    paste <- data[, !unlist(lapply(data, is.numeric)), drop = FALSE]
    norm_data <- cbind(norm_data, paste)

    norm_data <- norm_data[, c(colnames(norm_data[,!unlist(lapply(norm_data, is.numeric)), drop=FALSE]), colnames(norm_data[,unlist(lapply(norm_data, is.numeric))]))]

    return(norm_data)
  }



model_data <- function(species_data, country_model, predictors_count, pair_model, predictors_pair)
  {
    newdat1 <- pair_model[,c(colnames(pair_model[,!unlist(lapply(pair_model, is.numeric)), drop=FALSE]), predictors_pair)]
    newdat1 <- newdat1[which(newdat1$Country_A %in% alldat_count_list),]
    newdat1 <- newdat1[which(newdat1$Country_B %in% alldat_count_list),]
    newdat1=newdat1[order(newdat1$Country_A,newdat1$Country_B),]
    getcommon<-function(sp_com)
    {
    	tmp<-sp_com[match(newdat1$pair, species_data$pair1)]
	pos=is.na(tmp)
	tmp[pos]=sp_com[match(newdat1$pair[pos], species_data$pair2)]
	return(tmp)
    }
    
    newdat1$Sp_num <- getcommon(species_data$common)
    newdat1$Sp_num1995 <- getcommon(species_data$common1995)
    newdat1$Sp_num2001 <- getcommon(species_data$common2001)
    
    newdat1 <- na.omit(newdat1)

    sub_count <- country_model[, c(predictors_count)]

    newdat2 <- as.data.frame(x=matrix(nrow=nrow(newdat1), ncol=(length(predictors_count)+3)))
    names(newdat2) <- c("Country_A", "Country_B", "pair", paste(predictors_count))
    newdat2$pair <- newdat1$pair
    newdat2$Country_A <- newdat1$Country_A
    newdat2$Country_B <- newdat1$Country_B

    for (i in 1:nrow(newdat2))
      {
        pair <- as.list(newdat2[i, c("Country_A", "Country_B")])
        for (j in 1:length(predictors_count))
          {
            predictor <- predictors_count[j]
            sub <- country_model[which(country_model$country %in% pair), c(predictor)]
            #newdat2[i, (j+3)] <- mean(sub) ***** Some should be means, some sums, but just sum for now to run something.
            newdat2[i, (j+3)] <- sum(sub)
          }
      }

    newdat <- cbind(newdat1, newdat2[,c(predictors_count)])
    newdat <- na.omit(newdat)
    return(newdat)
  }
fill_dates<-function(inv,s)
{
	s=s[s$Region %in% alldat_count_list,]
	s=s[s$Island != "yes",]
	s$TaxonName=gsub(" ","_",s$TaxonName)
	s=s[s$TaxonName %in% colnames(inv),]
	inv2=as.matrix(inv[,-1])
	pos= which(inv2 == 1)
	s$combo=paste(s$Region,s$TaxonName)
	fr= tapply(s$FirstRecord,paste(s$Region,s$TaxonName),function(x){return(x)})
	rn=pos %% nrow(inv2)
	rn[rn==0]=nrow(inv2)
	cn= floor((pos-1)/nrow(inv))+1
	lst=paste(inv$Country[rn],colnames(inv2)[cn])
	pos2=which(lst %in% names(fr))
	inv2[pos[pos2]]=fr[lst[pos2]]
	return(inv2)
}

run_model<-function(y,predictors_count, predictors_pair, name, paired=T)
{
	if(paired)
		all_predictors <- c(predictors_count, predictors_pair)
	else
		all_predictors <- predictors_count
#	model1 <- glm(formula = paste(y," ~ ", paste(all_predictors, collapse = '+') ), family = gaussian, data = curdat)
#	model1 <- lm(formula = paste(y," ~ Country_B+Country_A+", paste(all_predictors, collapse = '+')), data = curdat)
#	model1 <- lmer(formula(paste(y," ~ ", paste(all_predictors, collapse = '+')," +(1 | Country_B)")), data = curdat, REML=T)
	model1 <- lmerTest::lmer(formula(paste(y," ~ ", paste(all_predictors, collapse = '+')," +(1 | Country_B)+(1| Country_A)")), data = curdat, REML=T)
#	s=as.data.frame(summary(model1)$coefficients[-1,c(1,2,4)])
	s=as.data.frame(summary(model1)$coefficients)[,c(1,2,5)]
	sig=rep("",nrow(s))
	sig[s[,3]<0.1]="."
	sig[s[,3]<0.05]="*"
#	sig[abs(s[,3])>1.68]="."
#	sig[abs(s[,3])>1.96]="*"
	s$sig=sig
	s$model_name= name
	s$y=y
	return(s)
	#print(summary(model1))
#	return(NULL)
}


#Directional functions 
double_pairs<-function(pair_model) #consider both directions Country_A to B and B to A.
{
	pos=which(names(pair_model) %in% c("Country_A","Country_B","TradeAtoB","TradeBtoA"))
	pos2=1:ncol(pair_model)
	pos2[pos]=pos[c(2,1,4,3)]
	pair_model2=pair_model[,pos2]
	names(pair_model2)=names(pair_model)
	tmp=rbind(pair_model,pair_model2)
	tmp=tmp[order(tmp$Country_A,tmp$Country_B),]
	return(tmp)
}

common_direct<-function(dataset,date_t=0,bef_aft="a")
{
    #to get directionality, can probably just modify this function (2 lines) 
    #if both get invaded at the same time, do not count it. If don't know both dates, don't count, but otherwise assume unknowns are early invasions (in other model, it is set to 1995). Currently, it would act as the first invasions (which might not be reasonable).
    #can modify that later, by setting all unknown dates to NA, so act as neither sources nor destinations.
    #can do it by simply using subtraction, and then determining whether the dates are positive.
    tmp_data=as.matrix(dataset[,-1])
    pos=tapply(1:nrow(dataset), dataset$Country, function(x){return(x)})
    pairs=sp_pairs[,c("Country_A","Country_B")]
    pairs$posA=pos[as.character(pairs$Country_A)]
    pairs$posB=pos[as.character(pairs$Country_B)]
    if(date_t>0)
    {
    	#anything before date, set to zero. later add numbers. If one not invaded, is NA already. If either is after date, value <>0. If both before, value is zero. If still zero, set to NA. 
    	#note unknown dates are set at 1, which then gets set to zero here
    	if(bef_aft=="a")
    		tmp_data[tmp_data<date_t]=0
    	else
    		tmp_data[tmp_data>=date_t]=NA #damn these are set to zero, so act as sources for sp_num_b
    	
    }
	#use subtraction so can know which came first
    tmp=by(pairs,pairs$Country_A,function(x){
	return(sweep(tmp_data[x$posB,],2, tmp_data[x$posA[1],],"-"))
	})
    tmp1=do.call(rbind,tmp)
    tmp1[tmp1==0]=NA #both occurred at the same time, or before the starting date
    tmp2=apply(tmp1,1,function(x){length(which(x>0))}) #only include entries where posA was earlier than posB
    #check to see if want to exclude dates: want to keep numbers if at least one invasion occurred after date, so need to keep numbers before that too. So, again, can add, - NA + whatever is NA. 0+# is #. 0+0 is 0, and can exclude. 
    if(use_log==T)
	return(log(tmp2+1))	
    return(tmp2)	
}



direct_pairs_dat <- function(sp_pairs, predictors_count, country_pred)
  {
    pos=tapply(1:nrow(country_pred), country_pred$country, function(x){return(x)})
    newdat1=sp_pairs
    newdat1[,paste0(predictors_count,"_A")]=country_pred[pos[newdat1$Country_A],predictors_count]
    newdat1[,paste0(predictors_count,"_B")]=country_pred[pos[newdat1$Country_B],predictors_count]
    return(newdat1)
  }

run_model2<-function(y,paired=T)
{
	tmp=as.data.frame(run_model(y,nm,paired))
	
}

### Quim functions ####

#Pair_pred by QUIM. Used only for cluster. Version 2
pair_predClust2 <- function(df_pairs, df_country, columna_valor) {
  resultats <- character(nrow(df_pairs))
  
  for (i in 1:nrow(df_pairs)) {
    country_a <- df_pairs$Country_A[i]
    country_b <- df_pairs$Country_B[i]
    
    valor_a <- df_country[df_country$Country == country_a, columna_valor]
    valor_b <- df_country[df_country$Country == country_b, columna_valor]
    
    if (valor_a == "A" && valor_b == "A") {
      resultats[i] <- "AtoA"
    } else if (valor_a == "B" && valor_b == "B") {
      resultats[i] <- "BtoB"
    } else if (valor_a == "A" && valor_b == "B") {
      resultats[i] <- "AtoB"
    } else if (valor_a == "B" && valor_b == "A") {
      resultats[i] <- "BtoA"
    } else {
      resultats[i] <- NA
    }
  }
  
  return(resultats)
}

#
create_density_qqplot <- function(data, variable) {
  if (!is.numeric(data[[variable]])) {
    print("La variable no és numèrica.")
    return(NULL)
  }
  # Crear gràfic de densitat
  density_plot <- ggplot(data, aes_string(x = variable)) +
    geom_density(fill = "skyblue", color = "black") +
    labs(x = variable, y = "Densitat") +
    ggtitle("Gràfic de densitat")
  # Crear Q-Q plot
  qq_plot <- ggplot(data, aes(sample = .data[[variable]])) +
    geom_qq() +
    labs(x = "Quantils teòrics", y = "Quantils observats") +
    ggtitle("Q-Q plot")
  # Mostrar els dos gràfics de costat
  grid.arrange(density_plot, qq_plot, ncol = 2)
}


#
lmerRandom2.fn<-function(dataframe, y,predictors_cat,predictors_pair, name)
{
  all_predictors <- predictors_pair
  
  if (length(predictors_cat) > 0) {
    formula = as.formula(paste(y, "~", paste0(all_predictors, collapse="+"),"+", paste0(predictors_cat, collapse="+"), "+(1|Country_A)+(1|Country_B)"))
  } else {
    formula = as.formula(paste(y, "~", paste0(all_predictors, collapse="+"), "+(1|Country_A)+(1|Country_B)"))
  }
  
  
  model1 = lmerTest::lmer(formula = formula, data = dataframe)
  
  s=as.data.frame(summary(model1)$coefficients[,c(1,2,5)])
  sig=rep("",nrow(s))
  sig[s[,3]<0.1]="."
  sig[s[,3]<0.05]="*"
  s$sig=sig
  s$model_name= name
  s$y=y
  return(s)
}

#
glm.fn<-function(dataframe, y,predictors_cat, predictors_pair, name, paired=T)
{
  all_predictors <- predictors_pair
  
  if (length(predictors_cat) > 0) {
    formula = as.formula(paste(y, "~", paste(all_predictors, collapse="+"),"+", paste0(predictors_cat, collapse="+")))
  } else {
    formula = as.formula(paste(y," ~ ", paste(all_predictors, collapse = '+')))
  }
  
  model1 <- glm(formula = formula, family = gaussian, data = dataframe)
  
  s=as.data.frame(summary(model1)$coefficients[,c(1,2,4)])
  sig=rep("",nrow(s))
  sig[s[,3]<0.1]="."
  sig[s[,3]<0.05]="*"
  s$sig=sig
  s$model_name= name
  s$y=y
  return(s)
}



#
#
pair_pred2 <- function(distance, enviro_dist, communi_simi, tourism, trade)
{
  #    newdat1 <- enviro_dist[ ,c("Country_A", "Country_B", "mean_mostdiff", "mean_all", "propneg_mostdiff", "propneg_all")]
  newdat1 <- enviro_dist[ ,c("Country_A", "Country_B", "Overlap")]
  newdat1$pair <- paste(newdat1$Country_A,"-",newdat1$Country_B)
  newdat1 <- newdat1[which(newdat1$pair %in% pairs$pair1 | newdat1$pair %in% pairs$pair2), ]
  
  
  if (length(which(newdat1$pair %in% pairs$pair2)) > 0)
  {
    newdat1$pair <- pairs$pair1[match(newdat1$pair, pairs$pair2)]
    newdat1$pair[is.na(newdat1$pair)] <- sapply(which(is.na(newdat1$pair)), FUN = function(x)paste(newdat1$Country_A[x],"-",newdat1$Country_B[x]), simplify = TRUE)
  }
  
  newdat2 <- distance[,]
  pos <- duplicated(t(apply(newdat2[,c("Country_A", "Country_B")], 1, sort)))
  newdat2 <- newdat2[pos, ]
  newdat2$pair <- paste(newdat2$Country_A,"-",newdat2$Country_B)
  newdat2 <- newdat2[which(newdat2$pair %in% pairs$pair1 | newdat2$pair %in% pairs$pair2), ]
  if (length(which(newdat2$pair %in% pairs$pair2)) > 0)
  {
    newdat2$pair <- pairs$pair1[match(newdat2$pair, pairs$pair2)]
    newdat2$pair[is.na(newdat2$pair)] <- sapply(which(is.na(newdat2$pair)), FUN = function(x)paste(newdat2$Country_A[x],"-",newdat2$Country_B[x]), simplify = TRUE)
  }
  newdat2 <- newdat2[match(newdat1$pair, newdat2$pair), c("Distance_km", "Shared_km")]
  
  newdat3 <- communi_simi[, c("Country_A", "Country_B", "Mainland_all", "Mainland_plants", "Mainland_invertebrates", "Mainland_vertebrates")]
  pos2 <- duplicated(t(apply(newdat3[,c("Country_A", "Country_B")], 1, sort)))
  newdat3 <- newdat3[pos2, ]
  newdat3$pair <- paste(newdat3$Country_A,"-",newdat3$Country_B)
  newdat3 <- newdat3[which(newdat3$pair %in% pairs$pair1 | newdat3$pair %in% pairs$pair2), ]
  if (length(which(newdat3$pair %in% pairs$pair2)) > 0)
  {
    newdat3$pair <- pairs$pair1[match(newdat3$pair, pairs$pair2)]
    newdat3$pair[is.na(newdat3$pair)] <- sapply(which(is.na(newdat3$pair)), FUN = function(x)paste(newdat3$Country_A[x],"-",newdat3$Country_B[x]), simplify = TRUE)
  }
  newdat3 <- newdat3[match(newdat1$pair, newdat3$pair), c("Mainland_all", "Mainland_plants", "Mainland_invertebrates", "Mainland_vertebrates")]
  
  
  newdat4 <- newdat1[,c("Country_A", "Country_B", "pair")]
  sub_trade1 <- trade[which(rownames(trade) %in% alldat_count_list), which(colnames(trade) %in% alldat_count_list), ]
  #mean_trade <- apply(sub_trade1, c(1,2), mean)
  sum_trade <- apply(sub_trade1, c(1,2), sum)
  
  AtoB <- function(X)
  {
    #value <- mean_trade[newdat4$Country_A[X], newdat4$Country_B[X]]
    value <- sum_trade[newdat4$Country_A[X], newdat4$Country_B[X]]
    return(value)
  }
  
  BtoA <- function(X)
  {
    #value <- mean_trade[newdat4$Country_B[X], newdat4$Country_A[X]]
    value <- sum_trade[newdat4$Country_B[X], newdat4$Country_A[X]]
    return(value)
  }
  
  newdat4$TradeAtoB <- as.numeric(lapply(X = 1:nrow(newdat4), FUN=AtoB))
  newdat4$TradeBtoA <- as.numeric(lapply(X = 1:nrow(newdat4), FUN=BtoA))
  newdat4$TotalPairTrade <- newdat4$TradeAtoB + newdat4$TradeBtoA
  
  newdat4 <- newdat4[match(newdat1$pair, newdat4$pair), c("TradeAtoB", "TradeBtoA", "TotalPairTrade")]
  
  
  # Creació de newdat5 per calcular les mitjanes de TradeAtoB i TradeBtoA per cada any
  newdat5 <- newdat1[, c("Country_A", "Country_B", "pair")]
  
  for (start_year in 1995:2018) {
    sub_trade_slice <- trade[,,(start_year-1994):dim(baci)[3]]  # Selecciona des del slice de start_year fins a l'últim (2018).
    sum_trade_slice <- apply(sub_trade_slice, c(1, 2), sum)  # Calcula la suma per cada parell de països
    
    # Funcions per obtenir el valor mitjà en el rang d'anys seleccionat
    AtoB_year <- function(X) {
      value <- sum_trade_slice[newdat5$Country_A[X], newdat5$Country_B[X]]
      return(value)
    }
    
    BtoA_year <- function(X) {
      value <- sum_trade_slice[newdat5$Country_B[X], newdat5$Country_A[X]]
      return(value)
    }
    
    # Afegim les noves columnes per cada any
    newdat5[[paste0("TradeAtoB_", start_year)]] <- as.numeric(lapply(X = 1:nrow(newdat5), FUN = AtoB_year))
    newdat5[[paste0("TradeBtoA_", start_year)]] <- as.numeric(lapply(X = 1:nrow(newdat5), FUN = BtoA_year))
  }
  
  ## Newdat6: tourism
  newdat6 <- newdat1[,c("Country_A", "Country_B")]
  newdat6 = left_join(newdat6, tourism)
  newdat6[is.na(newdat6)] <- 0
  
  # Unim newdat5 amb la resta de dades
  newdat <- cbind(newdat1, newdat2, newdat3, newdat6, newdat4, newdat5)
  
  #    newdat <- newdat[, c("Country_A","Country_B", "pair", "Distance_km", "Shared_km", "mean_mostdiff", "mean_all", "propneg_mostdiff", "propneg_all", "Mainland_all", "Mainland_plants", "Mainland_invertebrates", "Mainland_vertebrates", "TradeAtoB", "TradeBtoA", "TotalPairTrade")]
  #    names(newdat) <- c("Country_A","Country_B", "pair", "phys_dist", "shared_border", "meancelldifference_largest", "meancelldifference_all", "proportdifferent_largest", "proportdifferent_all", "ias_all_comm_sim", "ias_plants_comm_sim", "ias_inverts_comm_sim", "ias_vertebr_comm_sim", "TradeAtoB", "TradeBtoA", "TotalPairTrade")
  
  newdat <- newdat[, c("Country_A","Country_B", "pair", "Distance_km", "Shared_km", "Overlap", "AirPassMean", "Mainland_all", "Mainland_plants", "Mainland_invertebrates", "Mainland_vertebrates", "TradeAtoB", "TradeBtoA", "TotalPairTrade",
                       "TradeAtoB_1995","TradeAtoB_1996","TradeAtoB_1997","TradeAtoB_1998","TradeAtoB_1999","TradeAtoB_2000","TradeAtoB_2001","TradeAtoB_2002","TradeAtoB_2003","TradeAtoB_2004","TradeAtoB_2005","TradeAtoB_2006",
                       "TradeAtoB_2007","TradeAtoB_2008","TradeAtoB_2009","TradeAtoB_2010","TradeAtoB_2011","TradeAtoB_2012","TradeAtoB_2013","TradeAtoB_2014","TradeAtoB_2015","TradeAtoB_2016","TradeAtoB_2017","TradeAtoB_2018",
                       "TradeBtoA_1995","TradeBtoA_1996","TradeBtoA_1997","TradeBtoA_1998","TradeBtoA_1999","TradeBtoA_2000","TradeBtoA_2001","TradeBtoA_2002","TradeBtoA_2003","TradeBtoA_2004","TradeBtoA_2005","TradeBtoA_2006",
                       "TradeBtoA_2007","TradeBtoA_2008","TradeBtoA_2009","TradeBtoA_2010","TradeBtoA_2011","TradeBtoA_2012","TradeBtoA_2013","TradeBtoA_2014","TradeBtoA_2015","TradeBtoA_2016","TradeBtoA_2017","TradeBtoA_2018")]
  names(newdat) <- c("Country_A","Country_B", "pair", "phys_dist", "shared_border", "overlap", "air_pass","ias_all_comm_sim", "ias_plants_comm_sim", "ias_inverts_comm_sim", "ias_vertebr_comm_sim", "TradeAtoB", "TradeBtoA", "TotalPairTrade",
                     "TradeAtoB_1995","TradeAtoB_1996","TradeAtoB_1997","TradeAtoB_1998","TradeAtoB_1999","TradeAtoB_2000","TradeAtoB_2001","TradeAtoB_2002","TradeAtoB_2003","TradeAtoB_2004","TradeAtoB_2005","TradeAtoB_2006",
                     "TradeAtoB_2007","TradeAtoB_2008","TradeAtoB_2009","TradeAtoB_2010","TradeAtoB_2011","TradeAtoB_2012","TradeAtoB_2013","TradeAtoB_2014","TradeAtoB_2015","TradeAtoB_2016","TradeAtoB_2017","TradeAtoB_2018",
                     "TradeBtoA_1995","TradeBtoA_1996","TradeBtoA_1997","TradeBtoA_1998","TradeBtoA_1999","TradeBtoA_2000","TradeBtoA_2001","TradeBtoA_2002","TradeBtoA_2003","TradeBtoA_2004","TradeBtoA_2005","TradeBtoA_2006",
                     "TradeBtoA_2007","TradeBtoA_2008","TradeBtoA_2009","TradeBtoA_2010","TradeBtoA_2011","TradeBtoA_2012","TradeBtoA_2013","TradeBtoA_2014","TradeBtoA_2015","TradeBtoA_2016","TradeBtoA_2017","TradeBtoA_2018")
  newdat=newdat[order(newdat$Country_A,newdat$Country_B),]
  
  return(newdat)
}


