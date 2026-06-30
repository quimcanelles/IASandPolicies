#####################################################-
### D. Manuscript plots ###

library(tidyr); library(ggplot2); library(RColorBrewer); library(dplyr); library(gridExtra); library(ggrepel); library(ggforce) 
library(factoextra);library(factoextra); library(forcats); library(cluster); library(readxl); library(ggdendro)


### FIG.1 Map ####
#QGIS


### FIG.2 Heatmap ####
dir_df <- readRDS("scripts_FINAL/directed_norm.rds")
df = select(dir_df, c("Country_A","Country_B","sp_num"))
colnames(df)[3] = "sp_num"

#color
rampa_colors <- colorRampPalette(c("white", "aquamarine4"))
palette_colors <- rampa_colors(10)
palette_colors <- palette_colors[c(3:10)]

# Crear el plot utilitzant ggplot2
f2 = ggplot(df, aes(x = Country_B, y = Country_A, fill = sp_num)) + #size = sp_num
  geom_point(shape = 21, size=5) +  # Utilitzar cercles
  scale_fill_gradientn(colors = palette_colors, na.value = "grey50") +  # Paleta de colors YlOrBr
  #scale_size_continuous(range = c(3, 10)) +  # Escala de mida dels cercles
  theme_minimal() +  # Tema minimalista
  labs(x = "Country j", y = "Country i", fill = "sp_num", size = "sp_num") +  # Etiquetes
  theme(axis.text.x = element_text(angle = 45, hjust = 1))  # Girar etiquetes de l'eix X per millor llegibilitat
f2

ggsave("plots/f2_heatmap.pdf", f2, width = 8, height = 6)



### FIG.3 Cluster ####

#Dades
manage_data <- read.csv("Brian data_scripts/EU_managementscore_NRP.csv",stringsAsFactor=F);colnames(manage_data)[1] = "Country"

#Paisos
alldat_count_list = c("Austria","Belgium","Bulgaria","Cyprus","Czechia","Denmark","Estonia","Finland","France","Germany","Greece","Hungary","Ireland","Italy","Latvia","Lithuania","Netherlands","Poland","Portugal","Romania","Slovakia","Slovenia","Spain","Sweden","United Kingdom")

#clean
pos=which(names(manage_data) %in% c("X4.2.11.Declassification.system","X4.3.10.Criterion.B10","X4.7.5.Criterion.F.5"))
manage_data=manage_data[,-pos]

colnames(manage_data)[3:57] = c("A1","A2","A3","A4","A5","A6","A7","A8","A9","A10","A11","A12",
                                 "B1","B2","B3","B4","B5","B6","B7","B8","B9","B11","B12",
                                "C1","C2","C3","C4","C5","C6",
                                "D1","D2","D3","D4","D5","D6","D7",
                                "E1","E2","F1","F2","F3","F4","F6","F7",
                                "G1","G2","G3","G4","G5","G6","G7",
                                "H1","H2","I1","I2")

manage_data=manage_data[manage_data$Country %in% alldat_count_list,]

#Normalitzar valors per columnes
manage_data=manage_data[order(manage_data$Country),]
pos=ncol(manage_data)

manage2=apply(manage_data[,-c(1:2,(pos-2):pos)],2,scale) #Scale
rownames(manage2) = manage_data$Member.State
manage2 <- manage2[, !colnames(manage2) %in% c("D2", "A12")] #Selected from VIF and cor analysis
# 
# manage2=manage_data[,-c(1:2,(pos-2):pos)] #Not scale
# rownames(manage2) = manage_data$Member.State
# manage2 <- manage2[, !colnames(manage2) %in% c("D2", "A12")] #Selected from VIF and cor analysis



#### Type A ####  
manage3 = manage2s[,c(1:11)]
distance = dist(manage3,method = "euclidean")
pamvshortset <- pam(distance,2, diss = T)

#Plot cluster
# pa1=  fviz_cluster(pamvshortset, data = manage3, geom = "point", show.clust.cent = FALSE, palette = c("coral3", "aquamarine4")) +
#   labs(title = "A. Definition of IAS") +
#   geom_text_repel(aes(label = rownames(manage3)), size = 5, color="grey20", max.overlaps = Inf) +
#   theme_minimal(base_size = 16) +
#   theme(legend.position = "none"); pa1

#Plot cluster2
mds_res <- cmdscale(distance, k = 2)  # Reduir a 2 dimensions
mds_df <- as.data.frame(mds_res)
mds_df$cluster <- as.factor(pamvshortset$clustering)
mds_df$labels <- rownames(manage3)

pa3=ggplot(mds_df, aes(x = V1, y = V2, color = cluster)) +
  geom_point(size = 3) +
  geom_mark_hull(aes(fill = cluster), concavity = 5, expand = unit(3, "mm"), alpha = 0.3) +
  labs(title = "A. Definition of IAS", x = "MDS1", y = "MDS2") +
  theme_minimal(base_size = 16) +
  scale_color_manual(values = c("coral3", "aquamarine4")) +
  scale_fill_manual(values = c("coral3", "aquamarine4")) + 
  geom_text_repel(aes(label = labels), size = 4, color = "grey20", max.overlaps = Inf) +
  theme(legend.position = "none"); pa3

#Plot scores
cluster_data <- as.data.frame(cbind(manage3, Cluster = pamvshortset$clustering))
average_score <- aggregate(cluster_data[, -ncol(cluster_data)], by = list(Cluster = cluster_data$Cluster), FUN = mean)

## Convertim la primera columna en rownames
rownames(average_score) <- average_score[,1]
average_score <- average_score[,-1]
## Transformem el dataframe en un format adequat per a ggplot
df <- as.data.frame(t(average_score))
df$Cluster <- rownames(df)
df_long <- tidyr::pivot_longer(df, cols = -Cluster, names_to = "Variable", values_to = "Average_Score")
## Plot amb ggplot2
pa2=ggplot(df_long, aes(x = Cluster, y = Average_Score, fill = Variable,)) +
  geom_bar(stat = "identity", position = "dodge") +
  labs(title = "A. Definition of IAS", x = "", y = "Average score (scaled)") +
  scale_fill_manual(values = c("coral3", "aquamarine4")) +  # Canvia els colors aquí
  theme_minimal(base_size = 16) +
  theme(legend.position = "none", axis.text.x = element_text(angle = 45, hjust = 1)); pa2



#### Type B ####  
manage3 = manage2[,c(12:22)]
distance = dist(manage3,method = "euclidean")
pamvshortset <- pam(distance,2, diss = T)

#Plot cluster
# pb1=  fviz_cluster(pamvshortset, data = manage3, geom = "point", show.clust.cent = FALSE, palette = c("coral3", "aquamarine4")) +
#   labs(title = "B. Prevention") +
#   geom_text_repel(aes(label = rownames(manage3)), size = 5, color="grey20", max.overlaps = Inf) +
#   theme_minimal(base_size = 16) +
#   theme(legend.position = "none"); pb1

#Plot cluster2
mds_res <- cmdscale(distance, k = 2)  # Reduir a 2 dimensions
mds_df <- as.data.frame(mds_res)
mds_df$cluster <- as.factor(pamvshortset$clustering)
mds_df$labels <- rownames(manage3)

pb3=ggplot(mds_df, aes(x = V1, y = V2, color = cluster)) +
  geom_point(size = 3) +
  geom_mark_hull(aes(fill = cluster), concavity = 5, expand = unit(3, "mm"), alpha = 0.3) +
  labs(title = "Prevention", x = "MDS1", y = "MDS2") +
  theme_minimal(base_size = 16) +
  scale_color_manual(values = c("#E18727", "#7876B1")) +
  scale_fill_manual(values = c("#E18727", "#7876B1")) + 
  geom_text_repel(aes(label = labels), size = 4, color = "grey20", max.overlaps = Inf) +
  theme(legend.position = "none"); pb3

#Plot scores
cluster_data <- as.data.frame(cbind(manage3, Cluster = pamvshortset$clustering))
average_score <- aggregate(cluster_data[, -ncol(cluster_data)], by = list(Cluster = cluster_data$Cluster), FUN = mean)

## Convertim la primera columna en rownames
rownames(average_score) <- average_score[,1]
average_score <- average_score[,-1]
## Transformem el dataframe en un format adequat per a ggplot
df <- as.data.frame(t(average_score))
df$Cluster <- rownames(df)
df_long <- tidyr::pivot_longer(df, cols = -Cluster, names_to = "Variable", values_to = "Average_Score")
df_long$Cluster <- factor(df_long$Cluster, levels = c("B1", "B2", "B3", "B4", "B5", "B6", "B7", "B8", "B9", "B11", "B12"))

## Plot amb ggplot2
pb2=ggplot(df_long, aes(x = Cluster, y = Average_Score, fill = Variable,)) +
  geom_bar(stat = "identity", position = "dodge") +
  labs(title = "", x = "Policies", y = "Average score (scaled)") +
  scale_fill_manual(values = c("#E18727", "#7876B1")) +  
  theme_minimal(base_size = 16) +
  theme(legend.position = "none", axis.text.x = element_text(angle = 45, hjust = 1)); pb2


#### Type C ####  
manage3 = manage2[,c(23:28)]
distance = dist(manage3,method = "euclidean")
pamvshortset <- pam(distance,2, diss = T)

#Plot cluster
# pc1=  fviz_cluster(pamvshortset, data = manage3, geom = "point", show.clust.cent = FALSE, palette = c("aquamarine4","coral3")) +
#   labs(title = "C. Early warning") +
#   geom_text_repel(aes(label = rownames(manage3)), size = 5, color="grey20", max.overlaps = Inf) +
#   theme_minimal(base_size = 16) +
#   theme(legend.position = "none"); pc1

#Plot cluster2
mds_res <- cmdscale(distance, k = 2)  # Reduir a 2 dimensions
mds_df <- as.data.frame(mds_res)
mds_df$cluster <- as.factor(pamvshortset$clustering)
mds_df$labels <- rownames(manage3)

pc3=ggplot(mds_df, aes(x = V1, y = V2, color = cluster)) +
  geom_point(size = 3) +
  geom_mark_hull(aes(fill = cluster), concavity = 5, expand = unit(3, "mm"), alpha = 0.3) +
  labs(title = "Early warning", x = "MDS1", y = "MDS2") +
  theme_minimal(base_size = 16) +
  scale_color_manual(values = c("#7876B1","#E18727")) +# Canvia els colors aquí
  scale_fill_manual(values = c("#7876B1","#E18727" )) + # Canvia els colors aquí
  geom_text_repel(aes(label = labels), size = 4, color = "grey20", max.overlaps = Inf) +
  theme(legend.position = "none"); pc3

#Plot scores
cluster_data <- as.data.frame(cbind(manage3, Cluster = pamvshortset$clustering))
average_score <- aggregate(cluster_data[, -ncol(cluster_data)], by = list(Cluster = cluster_data$Cluster), FUN = mean)

## Convertim la primera columna en rownames
rownames(average_score) <- average_score[,1]
average_score <- average_score[,-1]
## Transformem el dataframe en un format adequat per a ggplot
df <- as.data.frame(t(average_score))
df$Cluster <- rownames(df)
df_long <- tidyr::pivot_longer(df, cols = -Cluster, names_to = "Variable", values_to = "Average_Score")
## Plot amb ggplot2
pc2=ggplot(df_long, aes(x = Cluster, y = Average_Score, fill = Variable,)) +
  geom_bar(stat = "identity", position = "dodge") +
  labs(title = "", x = "Policies", y = "Average score (scaled)") +
  scale_fill_manual(values = c("#7876B1","#E18727" )) +  # Canvia els colors aquí
  theme_minimal(base_size = 16) +
  theme(legend.position = "none", axis.text.x = element_text(angle = 45, hjust = 1)); pc2


#### Type D ####  
manage3 = manage2[,c(29:34)]
distance = dist(manage3,method = "euclidean")
pamvshortset <- pam(distance,2, diss = T)

#Plot cluster
# pd1=  fviz_cluster(pamvshortset, data = manage3, geom = "point", show.clust.cent = FALSE, palette = c("coral3", "aquamarine4")) +
#   labs(title = "D. Control and restoration") +
#   geom_text_repel(aes(label = rownames(manage3)), size = 5, color="grey20", max.overlaps = Inf) + # Aquí he canviat max.overlaps a Inf
#   theme_minimal(base_size = 16) +
#   theme(legend.position = "none"); pd1

#Plot cluster2
mds_res <- cmdscale(distance, k = 2)  # Reduir a 2 dimensions
mds_df <- as.data.frame(mds_res)
mds_df$cluster <- as.factor(pamvshortset$clustering)
mds_df$labels <- rownames(manage3)
mds_df$V1[mds_df$labels=="RO"]=mds_df$V1[mds_df$labels=="RO"]-0.00005

pd3=ggplot(mds_df, aes(x = V1, y = V2, color = cluster)) +
  geom_point(size = 3) +
  geom_mark_hull(aes(fill = cluster), concavity = 5, expand = unit(3, "mm"), alpha = 0.3) +
  labs(title = "Control and restoration", x = "MDS1", y = "MDS2") +
  theme_minimal(base_size = 16) +
  scale_color_manual(values = c("#E18727", "#7876B1")) +
  scale_fill_manual(values = c("#E18727", "#7876B1")) +  
  geom_text_repel(aes(label = labels), size = 4, color = "grey20", max.overlaps = Inf) +
  theme(legend.position = "none"); pd3

#Plot scores
cluster_data <- as.data.frame(cbind(manage3, Cluster = pamvshortset$clustering))
average_score <- aggregate(cluster_data[, -ncol(cluster_data)], by = list(Cluster = cluster_data$Cluster), FUN = mean)

## Convertim la primera columna en rownames
rownames(average_score) <- average_score[,1]
average_score <- average_score[,-1]
## Transformem el dataframe en un format adequat per a ggplot
df <- as.data.frame(t(average_score))
df$Cluster <- rownames(df)
df_long <- tidyr::pivot_longer(df, cols = -Cluster, names_to = "Variable", values_to = "Average_Score")
## Plot amb ggplot2
pd2=ggplot(df_long, aes(x = Cluster, y = Average_Score, fill = Variable,)) +
  geom_bar(stat = "identity", position = "dodge") +
  labs(title = "", x = "Policies", y = "Average score (scaled)") +
  scale_fill_manual(values = c("#E18727", "#7876B1")) +  # Canvia els colors aquí
  theme_minimal(base_size = 16) +
  theme(legend.position = "none", axis.text.x = element_text(angle = 45, hjust = 1)); pd2


#### Type G ####  
manage3 = manage2[,c(43:49)]
distance = dist(manage3,method = "euclidean")
pamvshortset <- pam(distance,2, diss = T)

#Plot cluster
# pg1=  fviz_cluster(pamvshortset, data = manage3, geom = "point", show.clust.cent = FALSE, palette = c("coral3", "aquamarine4")) +
#   labs(title = "G. Capacity building") +
#   geom_text_repel(aes(label = rownames(manage3)), size = 5, color="grey20", max.overlaps = Inf) +
#   theme_minimal(base_size = 16) +
#   theme(legend.position = "none"); pg1

#Plot cluster2
mds_res <- cmdscale(distance, k = 2)  # Reduir a 2 dimensions
mds_df <- as.data.frame(mds_res)
mds_df$cluster <- as.factor(pamvshortset$clustering)
mds_df$labels <- rownames(manage3)

pg3=ggplot(mds_df, aes(x = V1, y = V2, color = cluster)) +
  geom_point(size = 3) +
  geom_mark_hull(aes(fill = cluster), concavity = 5, expand = unit(3, "mm"), alpha = 0.3) +
  labs(title = "Capacity building", x = "MDS1", y = "MDS2") +
  theme_minimal(base_size = 16) +
  scale_color_manual(values = c("coral3", "aquamarine4")) +
  scale_fill_manual(values = c("coral3", "aquamarine4")) + 
  geom_text_repel(aes(label = labels), size = 4, color = "grey20", max.overlaps = Inf) +
  theme(legend.position = "none"); pg3

#Plot scores
cluster_data <- as.data.frame(cbind(manage3, Cluster = pamvshortset$clustering))
average_score <- aggregate(cluster_data[, -ncol(cluster_data)], by = list(Cluster = cluster_data$Cluster), FUN = mean)

## Convertim la primera columna en rownames
rownames(average_score) <- average_score[,1]
average_score <- average_score[,-1]
## Transformem el dataframe en un format adequat per a ggplot
df <- as.data.frame(t(average_score))
df$Cluster <- rownames(df)
df_long <- tidyr::pivot_longer(df, cols = -Cluster, names_to = "Variable", values_to = "Average_Score")
## Plot amb ggplot2
pg2=ggplot(df_long, aes(x = Cluster, y = Average_Score, fill = Variable,)) +
  geom_bar(stat = "identity", position = "dodge") +
  labs(title = "Capacity building", x = "", y = "Average score (scaled)") +
  scale_fill_manual(values = c("coral3", "aquamarine4")) +  # Canvia els colors aquí
  theme_minimal(base_size = 16) +
  theme(legend.position = "none", axis.text.x = element_text(angle = 45, hjust = 1)); pg2

  


## Tot junt i save
combined_plot <- grid.arrange(pb3,pc3,pd3,pb2,pc2,pd2,ncol = 3)
ggsave("plots/f3_cluster.pdf", combined_plot, width = 15, height = 9)
ggsave("plots/f3_cluster.png", combined_plot, width = 15, height = 9)


ggsave("C:/Users/Quim/OneDrive - Universitat de Girona/Publicacions/Davos2024/f3_cluster2.png", 
       combined_plot, width = 8, height = 22)










### FIG.4 Scatter GLM ####

create_scatterplot2 <- function(dades, x, y, model,color_by_country = F) {
  # Coefficients
  variable_index <- grep(paste0(x, "\\b"), rownames(model))
  slope <- model$Estimate[variable_index]
  intercept <- model$Estimate[1]
  
  #Line color according p-value
  p_value <- model$`Pr(>|t|)`[variable_index]
  line_color <- ifelse(p_value < 0.05, "coral3", "aquamarine4")
  
  #Color by country?
  color_aes <- if (color_by_country) "Country_B" else NULL
  
  # Plot
  p <- ggplot(dades, aes_string(x = x, y = y, color = color_aes)) +
    #geom_point() +
    geom_smooth(method="auto",span = 0.5, fill = "grey50", alpha = 0.3, linetype = "blank")+
    geom_abline(intercept = intercept, slope = slope, color = line_color, size = 1.5) +  # Afegim la línia de tendència
    labs(x = x, y = y) +
    ylim(-0.5, 1) +
    theme_bw()
  return(p)
}


#
create_boxplot <- function(dades, x, y, fill) {
  p <- ggplot(dades, aes_string(x = x, y = y, fill = fill)) +
    geom_boxplot(show.legend = FALSE) +
    labs(x = strsplit(x, "_")[[1]][1], y = "EAS a1995") +
    theme_bw()
  return(p)
}


#load
mod_all=readRDS("scripts_FINAL/OutputModels.rds")
#Tot i que es podria fer des de mod_all, jo ho faig des dels models correguts a alienscenarios_script3_FINAL
dir_df <- readRDS("scripts_FINAL/directed_norm.rds")
curdat=dir_df

mod=mod4

scatterplots <- list(
  create_scatterplot2(dades=curdat, x="phys_dist", y="sp_num_a1995",  model=mod, color_by_country = F),
  #create_scatterplot2(curdat,"shared_border_log","sp_num_a1995", mod),
  create_scatterplot2(curdat,"overlap","sp_num_a1995", mod),
  create_scatterplot2(curdat,"sum_survey","sp_num_a1995", mod),
  create_scatterplot2(curdat,"TradeAtoB","sp_num_a1995",  mod),
  create_scatterplot2(curdat,"pop_density_B","sp_num_a1995", mod),
  create_scatterplot2(curdat,"prot_area_B","sp_num_a1995", mod),
  create_scatterplot2(curdat,"surface_area_B","sp_num_a1995",  mod),
  create_scatterplot2(curdat,"sp_num_b1995","sp_num_a1995",  mod),
  create_boxplot(curdat, "ClusterA_countryB","sp_num_a1995","ClusterA_countryB"),
  create_boxplot(curdat, "ClusterB_countryB","sp_num_a1995","ClusterB_countryB"),
  create_boxplot(curdat, "ClusterC_countryB","sp_num_a1995","ClusterC_countryB"),
  create_boxplot(curdat, "ClusterD_countryB","sp_num_a1995","ClusterD_countryB"),
  create_boxplot(curdat, "ClusterG_countryB","sp_num_a1995","ClusterG_countryB")
)

p4=grid.arrange(grobs = scatterplots, ncol = 5, top = "");p4




### FIG.5 Models 1995-2008 ####
#Load
mods19952008 = readRDS("scripts_FINAL/models1995-2008.rds")
mod_hi = mods19952008[1]
mod_hiclus = mods19952008[2]
mod_ri = mods19952008[3]
mod_riclus = mods19952008[4]
mod_rc = mods19952008[5]
mod_rcclus = mods19952008[6]


#### Historical invasion ####
df1 <- data.frame(row.names = rownames(mod_hi[[1]]$'1995'),stringsAsFactors = FALSE)
for (year in 1995:2008) {
  estimates <- mod_hi[[1]][[as.character(year)]]
  df1[[as.character(year)]] <- estimates$Estimate
}
rownames(df1)=c("(Intercept)","8.Total management j","7.Surface area j","5.Population density j","6.Protected area j","1.Distance ij","2.Environ. similarity ij","3.Sampling effort ij","4.Trade i to j","4.AirTourism")  

df2 <- data.frame(row.names = rownames(mod_hi[[1]]$'1995'),stringsAsFactors = FALSE)
for (year in 1995:2008) {
  estimates <- mod_hi[[1]][[as.character(year)]]
  df2[[as.character(year)]] <- estimates$`Pr(>|t|)`
}
rownames(df2)=c("(Intercept)","8.Total management j","7.Surface area j","5.Population density j","6.Protected area j","1.Distance ij","2.Environ. similarity ij","3.Sampling effort ij","4.Trade i to j","4.AirTourism")  

# plot_data
plot_data <- data.frame()
for (category in rownames(df1)) {
  for (year in as.numeric(colnames(df1))) {
    value <- df1[category, as.character(year)]
    pval = df2[category, as.character(year)]
    significant = ifelse(pval<0.05, "sig", "nonsig") #0.1
    significant2 = ifelse(pval<0.05, "sig", "nonsig")
    color <- ifelse(value < 0, "coral3", "aquamarine4")
    plot_data <- rbind(plot_data, data.frame(Year = year, Category = category, Value = value, Pval=pval, Sig=significant,Sig2=significant2, Color = color))
  }
}

#Plot
years=as.numeric(colnames(df1))
p1 <- ggplot(filter(plot_data, Category != "(Intercept)"), aes(x = Year, y = fct_reorder(Category, desc(Category)), color = Color, alpha = Sig)) +
  geom_point(size = 8) +
  scale_color_identity() +
  scale_alpha_discrete(range = c(0.35, 1)) +
  #geom_text(data = filter(plot_data, Sig2 == "sig" & Category != "(Intercept)"), aes(label = "*"), size = 8, color = "black", vjust = 0.7, hjust=0.5)+
  theme_minimal() +
  labs(x = "Year", y = "", title = "Historic invasion") +
  #theme(axis.title = element_text(size = 14), plot.title = element_text(size = 20), axis.text.y = element_blank()) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1), axis.text = element_text(size=12),
        legend.position = "none", panel.grid.major = element_blank(),panel.grid.minor = element_blank())+ 
  scale_x_continuous(breaks = years); p1



#### HI + cluster ####
df1 <- data.frame(row.names = rownames(mod_hiclus[[1]]$'1995'),stringsAsFactors = FALSE)
for (year in 1995:2008) {
  estimates <- mod_hiclus[[1]][[as.character(year)]]
  df1[[as.character(year)]] <- estimates$Estimate
}
rownames(df1)=c("(Intercept)","7.Surface area j","5.Population density j","6.Protected area j",
                "8.2.Clus. Prevention j - gII","8.3.Clus. Early warning j - gII", "8.4.Clus. Control & restoration j - gII",
                "1.Distance ij","2.Environ. similarity ij","4.Trade i to j","3.Sampling effort ij","4.AirTourism")  
#Arreglar símbol Clust
df1[grepl("Clus.", rownames(df1)), ] <- df1[grepl("Clus.", rownames(df1)), ] * -1


df2 <- data.frame(row.names = rownames(mod_hiclus[[1]]$'1995'),stringsAsFactors = FALSE)
for (year in 1995:2008) {
  estimates <- mod_hiclus[[1]][[as.character(year)]]
  df2[[as.character(year)]] <- estimates$`Pr(>|t|)`
}
rownames(df2)=c("(Intercept)","7.Surface area j","5.Population density j","6.Protected area j",
                "8.2.Clus. Prevention j - gII","8.3.Clus. Early warning j - gII", "8.4.Clus. Control & restoration j - gII",
                "1.Distance ij","2.Environ. similarity ij","4.Trade i to j","3.Sampling effort ij","4.AirTourism")  

# plot_data
plot_data <- data.frame()
for (category in rownames(df1)) {
  for (year in as.numeric(colnames(df1))) {
    value <- df1[category, as.character(year)]
    pval = df2[category, as.character(year)]
    significant = ifelse(pval<0.05, "sig", "nonsig") #0.1
    significant2 = ifelse(pval<0.05, "sig", "nonsig")
    color <- ifelse(value < 0, "coral3", "aquamarine4")
    plot_data <- rbind(plot_data, data.frame(Year = year, Category = category, Value = value, Pval=pval, Sig=significant,Sig2=significant2, Color = color))
  }
}

#Plot
years=as.numeric(colnames(df1))
p2=ggplot(filter(plot_data, Category!="(Intercept)"), aes(x = Year,y = fct_reorder(Category, desc(Category)), color = Color, alpha = Sig)) +
  geom_point(size = 8) +
  scale_color_identity() +
  scale_alpha_discrete(range = c(0.35, 1)) +
  #geom_text(data = filter(plot_data, Sig2 == "sig" & Category != "(Intercept)"), aes(label = "*"), size = 8, color = "black", vjust = 0.7, hjust=0.5)+
  theme_minimal() +
  labs(x = "Year", y = "", title = "Historic invasion + Cluster") +
  theme(axis.title = element_text(size = 14), plot.title = element_text(size = 20), axis.text.y = element_blank()) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1), axis.text = element_text(size=12),
        legend.position = "none", panel.grid.major = element_blank(),panel.grid.minor = element_blank())+ 
  scale_x_continuous(breaks = years);p2



#### Recent invasion ####
df1 <- data.frame(row.names = rownames(mod_ri[[1]]$'1995'),stringsAsFactors = FALSE)
for (year in 1995:2008) {
  estimates <- mod_ri[[1]][[as.character(year)]]
  df1[[as.character(year)]] <- estimates$Estimate
}
rownames(df1)=c("(Intercept)","8.Total management j","7.Surface area j","5.Population density j","6.Protected area j","1.Distance ij","2.Environ. similarity ij","4.Trade i to j","3.Sampling effort ij","4.AirTourism")  

df2 <- data.frame(row.names = rownames(mod_ri[[1]]$'1995'),stringsAsFactors = FALSE)
for (year in 1995:2008) {
  estimates <- mod_ri[[1]][[as.character(year)]]
  df2[[as.character(year)]] <- estimates$`Pr(>|t|)`
}
rownames(df2)=c("(Intercept)","8.Total management j","7.Surface area j","5.Population density j","6.Protected area j","1.Distance ij","2.Environ. similarity ij","4.Trade i to j","3.Sampling effort ij","4.AirTourism")  


# plot_data
plot_data <- data.frame()
for (category in rownames(df1)) {
  for (year in as.numeric(colnames(df1))) {
    value <- df1[category, as.character(year)]
    pval = df2[category, as.character(year)]
    significant = ifelse(pval<0.05, "sig", "nonsig") #0.1
    significant2 = ifelse(pval<0.05, "sig", "nonsig")
    color <- ifelse(value < 0,"aquamarine4","coral3")
    plot_data <- rbind(plot_data, data.frame(Year = year, Category = category, Value = value, Pval=pval, Sig=significant,Sig2=significant2, Color = color))
  }
}
plot_data <- plot_data %>%
  mutate(Category2 = case_when(
    Category == "8.Total management j" ~ "1.Total management j",
    Category == "7.Surface area j" ~ "2.Surface area j",
    Category == "5.Population density j" ~ "4.Population density j",
    Category == "6.Protected area j" ~ "3.Protected area j",
    Category == "1.Distance ij" ~ "8.Distance ij",
    Category == "2.Environ. similarity ij" ~ "7.Environ. similarity ij",
    Category == "4.Trade i to j" ~ "5.Trade i to j",
    Category == "3.Sampling effort ij" ~ "6.Sampling effort ij",
    TRUE ~ Category  # Es manté igual si no compleix cap de les condicions anteriors
  ))

#Plot
years=as.numeric(colnames(df1))
p3=ggplot(filter(plot_data, Category!="(Intercept)"), aes(x = Year, y = fct_reorder(Category, desc(Category)), color = Color, alpha = Sig)) +
  geom_point(size = 8) +
  scale_color_identity() +
  scale_alpha_discrete(range = c(0.35, 1)) +
  #geom_text(data = filter(plot_data, Sig2 == "sig" & Category != "(Intercept)"), aes(label = "*"), size = 8, color = "black", vjust = 0.7, hjust=0.5)+
  theme_minimal() +
  labs(x = "Year", y = "", title = "Recent invasion") +
  #theme(axis.title = element_text(size = 14), plot.title = element_text(size = 20), axis.text.y = element_blank()) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1), axis.text = element_text(size=12),
        legend.position = "none", panel.grid.major = element_blank(),panel.grid.minor = element_blank())+ 
  scale_x_continuous(breaks = years); p3

# v1: triangles omplerts
years=as.numeric(colnames(df1))
p3_v1 <- ggplot(filter(plot_data, Category2 != "(Intercept)"), 
                aes(x = Year, y = fct_reorder(Category2, Category2), fill = Color, color = Color, alpha = Sig)) +
  geom_point(data = filter(plot_data, Category2 != "(Intercept)", Color == "coral3"),
             aes(shape = "triangle_down"), size = 8) +
  geom_point(data = filter(plot_data, Category2 != "(Intercept)", Color == "aquamarine4"),
             aes(shape = "triangle_up"), size = 8) +
  scale_shape_manual(values = c("triangle_up" = 24, "triangle_down" = 25)) +
  scale_fill_identity() + 
  scale_color_identity() +
  scale_alpha_manual(values = c("sig" = 1, "nonsig" = 0.35)) +
  labs(x = "Year", y = "", title = "Recent invasion") +
  theme_minimal() +
  theme(axis.title = element_text(size = 14), plot.title = element_text(size = 20), axis.text.y = element_blank()) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1), axis.text = element_text(size=12),
        legend.position = "none", panel.grid.major = element_blank(),panel.grid.minor = element_blank())+ 
  scale_x_continuous(breaks = years); p3_v1




#### RI + cluster ####
df1 <- data.frame(row.names = rownames(mod_riclus[[1]]$'1995'),stringsAsFactors = FALSE)
for (year in 1995:2008) {
  estimates <- mod_riclus[[1]][[as.character(year)]]
  df1[[as.character(year)]] <- estimates$Estimate
}
rownames(df1)=c("(Intercept)","7.Surface area j","5.Population density j","6.Protected area j",
                "8.2.Clus. Prevention j - gII","8.3.Clus. Early warning j - gII", "8.4.Clus. Control & restoration j - gII",
                "1.Distance ij","2.Environ. similarity ij","4.Trade i to j","3.Sampling effort ij","4.AirTourism")  
#Arreglar símbol Clust
df1[grepl("Clus.", rownames(df1)), ] <- df1[grepl("Clus.", rownames(df1)), ] * -1

df2 <- data.frame(row.names = rownames(mod_riclus[[1]]$'1995'),stringsAsFactors = FALSE)
for (year in 1995:2008) {
  estimates <- mod_riclus[[1]][[as.character(year)]]
  df2[[as.character(year)]] <- estimates$`Pr(>|t|)`
}
rownames(df2)=c("(Intercept)","7.Surface area j","5.Population density j","6.Protected area j",
                "8.2.Clus. Prevention j - gII","8.3.Clus. Early warning j - gII", "8.4.Clus. Control & restoration j - gII",
                "1.Distance ij","2.Environ. similarity ij","4.Trade i to j","3.Sampling effort ij","4.AirTourism")  

# plot_data
plot_data <- data.frame()
for (category in rownames(df1)) {
  for (year in as.numeric(colnames(df1))) {
    value <- df1[category, as.character(year)]
    pval = df2[category, as.character(year)]
    significant = ifelse(pval<0.05, "sig", "nonsig")
    significant2 = ifelse(pval<0.05, "sig", "nonsig")
    color <- ifelse(value < 0, "aquamarine4","coral3")
    plot_data <- rbind(plot_data, data.frame(Year = year, Category = category, Value = value, Pval=pval, Sig=significant,Sig2=significant2, Color = color))
  }
}
plot_data <- plot_data %>%
  mutate(Category2 = case_when(
    Category == "8.2.Clus. Prevention j - gII" ~ "1.2.Clus. Prevention j - gII",
    Category == "8.3.Clus. Early warning j - gII" ~ "1.3.Clus. Early warning j - gII",
    Category == "8.4.Clus. Control & restoration j - gII" ~ "1.4.Clus. Control & restoration j - gII",
    Category == "7.Surface area j" ~ "2.Surface area j",
    Category == "5.Population density j" ~ "4.Population density j",
    Category == "6.Protected area j" ~ "3.Protected area j",
    Category == "1.Distance ij" ~ "8.Distance ij",
    Category == "2.Environ. similarity ij" ~ "7.Environ. similarity ij",
    Category == "4.Trade i to j" ~ "5.Trade i to j",
    Category == "3.Sampling effort ij" ~ "6.Sampling effort ij",
    TRUE ~ Category  # Es manté igual si no compleix cap de les condicions anteriors
  ))

#Plot
years=as.numeric(colnames(df1))
p4=ggplot(filter(plot_data, Category!="(Intercept)"), aes(x = Year, y = fct_reorder(Category, desc(Category)), color = Color, alpha = Sig)) +
  geom_point(size = 8) +
  scale_color_identity() +
  scale_alpha_discrete(range = c(0.35, 1)) +
  #geom_text(data = filter(plot_data, Sig2 == "sig" & Category != "(Intercept)"), aes(label = "*"), size = 8, color = "black", vjust = 0.7, hjust=0.5)+
  theme_minimal() +
  labs(x = "Year", y = "", title = "Recent invasion + Cluster") +
  #theme(axis.title = element_text(size = 14), plot.title = element_text(size = 20), axis.text.y = element_blank()) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1), axis.text = element_text(size=12),
        legend.position = "none", panel.grid.major = element_blank(),panel.grid.minor = element_blank())+ 
  scale_x_continuous(breaks = years);p4

# v1: triangles omplerts
years=as.numeric(colnames(df1))
p4_v1 <- ggplot(filter(plot_data, Category2 != "(Intercept)"), 
                aes(x = Year, y = fct_reorder(Category2, Category2), fill = Color, color = Color, alpha = Sig)) +
  geom_point(data = filter(plot_data, Category2 != "(Intercept)", Color == "coral3"),
             aes(shape = "triangle_down"), size = 8) +
  geom_point(data = filter(plot_data, Category2 != "(Intercept)", Color == "aquamarine4"),
             aes(shape = "triangle_up"), size = 8) +
  scale_shape_manual(values = c("triangle_up" = 24, "triangle_down" = 25)) +
  scale_fill_identity() + 
  scale_color_identity() +
  scale_alpha_manual(values = c("sig" = 1, "nonsig" = 0.35)) +
  labs(x = "Year", y = "", title = "Recent invasion + Cluster") +
  theme_minimal() +
  theme(axis.title = element_text(size = 14), plot.title = element_text(size = 20), axis.text.y = element_blank()) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1), axis.text = element_text(size=12),
        legend.position = "none", panel.grid.major = element_blank(),panel.grid.minor = element_blank())+ 
  scale_x_continuous(breaks = years); p4_v1


#### Rate Change ####
df1 <- data.frame(row.names = rownames(mod_rc[[1]]$'1995'),stringsAsFactors = FALSE)
for (year in 1995:2008) {
  estimates <- mod_rc[[1]][[as.character(year)]]
  df1[[as.character(year)]] <- estimates$Estimate
}
rownames(df1)=c("(Intercept)","9.EAS before 1995 j","8.Total management j","7.Surface area j","5.Population density j","6.Protected area j","1.Distance ij","2.Environ. similarity ij","4.Trade i to j","3.Sampling effort ij","4.AirTourism")  

df2 <- data.frame(row.names = rownames(mod_rc[[1]]$'1995'),stringsAsFactors = FALSE)
for (year in 1995:2008) {
  estimates <- mod_rc[[1]][[as.character(year)]]
  df2[[as.character(year)]] <- estimates$`Pr(>|t|)`
}
rownames(df2)=c("(Intercept)","9.EAS before 1995 j","8.Total management j","7.Surface area j","5.Population density j","6.Protected area j","1.Distance ij","2.Environ. similarity ij","4.Trade i to j","3.Sampling effort ij","4.AirTourism")  

# plot_data
plot_data <- data.frame()
for (category in rownames(df1)) {
  for (year in as.numeric(colnames(df1))) {
    value <- df1[category, as.character(year)]
    pval = df2[category, as.character(year)]
    significant = ifelse(pval<0.05, "sig", "nonsig") #0.1
    significant2 = ifelse(pval<0.05, "sig", "nonsig")
    color <- ifelse(value < 0, "aquamarine4","coral3")
    plot_data <- rbind(plot_data, data.frame(Year = year, Category = category, Value = value, Pval=pval, Sig=significant,Sig2=significant2, Color = color))
  }
}
plot_data <- plot_data %>%
  mutate(Category2 = case_when(
    Category == "8.Total management j" ~ "1.Total management j",
    Category == "7.Surface area j" ~ "2.Surface area j",
    Category == "5.Population density j" ~ "4.Population density j",
    Category == "6.Protected area j" ~ "3.Protected area j",
    Category == "1.Distance ij" ~ "8.Distance ij",
    Category == "2.Environ. similarity ij" ~ "7.Environ. similarity ij",
    Category == "4.Trade i to j" ~ "5.Trade i to j",
    Category == "3.Sampling effort ij" ~ "6.Sampling effort ij",
    Category == "9.EAS before 1995 j" ~ "0.EAS before 1995 j",
    TRUE ~ Category  # Es manté igual si no compleix cap de les condicions anteriors
  ))

#Plot
years=as.numeric(colnames(df1))
p5=ggplot(filter(plot_data, Category!="(Intercept)"), aes(x = Year, y = fct_reorder(Category, desc(Category)), color = Color, alpha = Sig)) +
  geom_point(size = 8) +
  scale_color_identity() +
  scale_alpha_discrete(range = c(0.35, 1)) +
  #geom_text(data = filter(plot_data, Sig2 == "sig" & Category != "(Intercept)"), aes(label = "*"), size = 8, color = "black", vjust = 0.7, hjust=0.5)+
  theme_minimal() +
  labs(x = "Year", y = "", title = "Rate Change") +
  #theme(axis.title = element_text(size = 14), plot.title = element_text(size = 20), axis.text.y = element_blank()) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1), axis.text = element_text(size=12),
        legend.position = "none", panel.grid.major = element_blank(),panel.grid.minor = element_blank())+ 
  scale_x_continuous(breaks = years); p5

# v1: triangles omplerts
years=as.numeric(colnames(df1))
p5_v1 <- ggplot(filter(plot_data, Category2 != "(Intercept)"), 
                aes(x = Year, y = fct_reorder(Category2, Category2), fill = Color, color = Color, alpha = Sig)) +
  geom_point(data = filter(plot_data, Category2 != "(Intercept)", Color == "coral3"),
             aes(shape = "triangle_down"), size = 8) +
  geom_point(data = filter(plot_data, Category2 != "(Intercept)", Color == "aquamarine4"),
             aes(shape = "triangle_up"), size = 8) +
  scale_shape_manual(values = c("triangle_up" = 24, "triangle_down" = 25)) +
  scale_fill_identity() + 
  scale_color_identity() +
  scale_alpha_manual(values = c("sig" = 1, "nonsig" = 0.35)) +
  labs(x = "Year", y = "", title = "Rate Change") +
  theme_minimal() +
  theme(axis.title = element_text(size = 14), plot.title = element_text(size = 20), axis.text.y = element_blank()) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1), axis.text = element_text(size=12),
        legend.position = "none", panel.grid.major = element_blank(),panel.grid.minor = element_blank())+ 
  scale_x_continuous(breaks = years); p5_v1




#### RC + cluster ####
df1 <- data.frame(row.names = rownames(mod_rcclus[[1]]$'1995'),stringsAsFactors = FALSE)
for (year in 1995:2008) {
  estimates <- mod_rcclus[[1]][[as.character(year)]]
  df1[[as.character(year)]] <- estimates$Estimate
}
rownames(df1)=c("(Intercept)","9.EAS before 1995 j","7.Surface area j","5.Population density j","6.Protected area j",
                "8.2.Clus. Prevention j - gII","8.3.Clus. Early warning j - gII", "8.4.Clus. Control & restoration j - gII",
                "1.Distance ij","2.Environ. similarity ij","4.Trade i to j","3.Sampling effort ij")  
#Arreglar símbol Clust
df1[grepl("Clus.", rownames(df1)), ] <- df1[grepl("Clus.", rownames(df1)), ] * -1

df2 <- data.frame(row.names = rownames(mod_rcclus[[1]]$'1995'),stringsAsFactors = FALSE)
for (year in 1995:2008) {
  estimates <- mod_rcclus[[1]][[as.character(year)]]
  df2[[as.character(year)]] <- estimates$`Pr(>|t|)`
}
rownames(df2)=c("(Intercept)","9.EAS before 1995 j","7.Surface area j","5.Population density j","6.Protected area j",
                "8.2.Clus. Prevention j - gII","8.3.Clus. Early warning j - gII", "8.4.Clus. Control & restoration j - gII",
                "1.Distance ij","2.Environ. similarity ij","4.Trade i to j","3.Sampling effort ij")  


# plot_data
plot_data <- data.frame()
for (category in rownames(df1)) {
  for (year in as.numeric(colnames(df1))) {
    value <- df1[category, as.character(year)]
    pval = df2[category, as.character(year)]
    significant = ifelse(pval<0.05, "sig", "nonsig") #0.1
    significant2 = ifelse(pval<0.05, "sig", "nonsig")
    color <- ifelse(value < 0,"aquamarine4","coral3")
    plot_data <- rbind(plot_data, data.frame(Year = year, Category = category, Value = value, Pval=pval, Sig=significant,Sig2=significant2, Color = color))
  }
}
plot_data <- plot_data %>%
  mutate(Category2 = case_when(
    Category == "8.2.Clus. Prevention j - gII" ~ "1.2.Clus. Prevention j - gII",
    Category == "8.3.Clus. Early warning j - gII" ~ "1.3.Clus. Early warning j - gII",
    Category == "8.4.Clus. Control & restoration j - gII" ~ "1.4.Clus. Control & restoration j - gII",
    Category == "7.Surface area j" ~ "2.Surface area j",
    Category == "5.Population density j" ~ "4.Population density j",
    Category == "6.Protected area j" ~ "3.Protected area j",
    Category == "1.Distance ij" ~ "8.Distance ij",
    Category == "2.Environ. similarity ij" ~ "7.Environ. similarity ij",
    Category == "4.Trade i to j" ~ "5.Trade i to j",
    Category == "3.Sampling effort ij" ~ "6.Sampling effort ij",
    Category == "9.EAS before 1995 j" ~ "0.EAS before 1995 j",
    TRUE ~ Category  # Es manté igual si no compleix cap de les condicions anteriors
  ))

#Plot
years=as.numeric(colnames(df1))
p6=ggplot(filter(plot_data, Category!="(Intercept)"), aes(x = Year, y = fct_reorder(Category, desc(Category)), color = Color, alpha = Sig)) +
  geom_point(size = 8) +
  scale_color_identity() +
  scale_alpha_discrete(range = c(0.35, 1)) +
  #geom_text(data = filter(plot_data, Sig2 == "sig" & Category != "(Intercept)"), aes(label = "*"), size = 8, color = "black", vjust = 0.7, hjust=0.5)+
  theme_minimal() +
  labs(x = "Year", y = "", title = "Rate Change + Cluster") +
  theme(axis.title = element_text(size = 14), plot.title = element_text(size = 20), axis.text.y = element_blank()) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1), axis.text = element_text(size=12),
        legend.position = "none", panel.grid.major = element_blank(),panel.grid.minor = element_blank())+ 
  scale_x_continuous(breaks = years);p6

#V1
years=as.numeric(colnames(df1))
p6_v1 <- ggplot(filter(plot_data, Category2 != "(Intercept)"), 
                aes(x = Year, y = fct_reorder(Category2, Category2), fill = Color, color = Color, alpha = Sig)) +
  geom_point(data = filter(plot_data, Category2 != "(Intercept)", Color == "coral3"),
             aes(shape = "triangle_down"), size = 8) +
  geom_point(data = filter(plot_data, Category2 != "(Intercept)", Color == "aquamarine4"),
             aes(shape = "triangle_up"), size = 8) +
  scale_shape_manual(values = c("triangle_up" = 24, "triangle_down" = 25)) +
  scale_fill_identity() + 
  scale_color_identity() +
  scale_alpha_manual(values = c("sig" = 1, "nonsig" = 0.35)) +
  labs(x = "Year", y = "", title = "Rate Change + Cluster") +
  theme_minimal() +
  theme(axis.title = element_text(size = 14), plot.title = element_text(size = 20), axis.text.y = element_blank()) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1), axis.text = element_text(size=12),
        legend.position = "none", panel.grid.major = element_blank(),panel.grid.minor = element_blank())+ 
  scale_x_continuous(breaks = years); p6_v1



#Tot junt and save
ggsave("plots/f5.1_models.png", p1, width = 6, height = 5)
ggsave("plots/f5.2_models.png", p2, width = 6, height = 5)
ggsave("plots/f5.3_models.png", p3_v1, width = 6, height = 5)
ggsave("plots/f5.4_models.png", p4_v1, width = 6, height = 5)
ggsave("plots/f5.5_models.png", p5_v1, width = 6, height = 5)
ggsave("plots/f5.6_models.png", p6_v1, width = 6, height = 5)


combined_plot <- grid.arrange(p1, p3, p5, p2, p4, p6, ncol = 3)
ggsave("plots/f5_models.pdf", combined_plot, width = 20, height = 9)
ggsave("plots/f5_models.png", combined_plot, width = 17, height = 9)




### Sup2.nIAS per year ####

alldat_count_list = c("Austria","Belgium","Bulgaria","Cyprus","Czechia","Denmark","Estonia","Finland","France","Germany","Greece","Hungary","Ireland","Italy","Latvia","Lithuania","Netherlands","Poland","Portugal","Romania","Slovakia","Slovenia","Spain","Sweden","United Kingdom")
sight_data <- readRDS("dades/first_sightings_full.rds")
sight_data$Region[sight_data$Region=="Czech Republic"]="Czechia"

sight_data2 <- read_excel("dades/GlobalAlienSpeciesFirstRecordDatabase_v3.1_freedata.xlsx",sheet = "FirstRecords")
sight_data2$Region[sight_data2$Region=="Czech Republic"]="Czechia"

##### Plots ####
countries25 = c("Austria","Belgium","Bulgaria","Cyprus","Czechia","Denmark","Estonia","Finland","France","Germany","Greece","Hungary","Ireland","Italy","Latvia","Lithuania","Netherlands","Poland","Portugal","Romania","Slovakia","Slovenia","Spain","Sweden","United Kingdom")
nIAS = sight_data2
nIAS$Country = nIAS$Region
nIAS <- nIAS %>%filter(Country %in% countries25)
nIAS=nIAS[order(nIAS$Country),]

#Acumulat tot junt
nIAS_acumulat <- nIAS %>%
  group_by(FirstRecord) %>%
  summarise(total_observacions = n()) %>%
  arrange(FirstRecord) %>%
  mutate(cumulative_sum = cumsum(total_observacions)) %>%
  mutate(rel_cum_sum = total_observacions / lag(cumulative_sum))

ggplot(nIAS_acumulat, aes(x = FirstRecord, y = cumulative_sum)) +
  geom_line(size = 2, colour="coral3") +
  scale_x_continuous(limits = c(1700, 2024)) +
  geom_vline(xintercept = 1995, colour = "coral3", linetype = "dashed", size = 1.3) +
  #geom_vline(xintercept = 2003, colour = "aquamarine3", linetype = "dashed", size = 1.3) +
  labs(title = "", x = "Year", y = "Cumulative EAS count") +
  theme_classic() +
  theme(
    axis.title = element_text(size = 16),       # Mida dels títols dels eixos
    axis.text = element_text(size = 14),        # Mida del text dels eixos
    axis.title.x = element_text(size = 18),     # Mida del títol de l'eix x
    axis.title.y = element_text(size = 18),     # Mida del títol de l'eix y
    axis.text.x = element_text(size = 14),      # Mida del text de l'eix x
    axis.text.y = element_text(size = 14)       # Mida del text de l'eix y
  )

#Relative value
ggplot(nIAS_acumulat, aes(x = FirstRecord, y = rel_cum_sum)) +
  geom_line(size = 2, colour="coral3") +
  scale_x_continuous(limits = c(1800, 2024)) +
  #scale_y_continuous(limits = c(1, 1.1)) +
  geom_vline(xintercept = 1995, colour = "coral3", linetype = "dashed", size = 1.3) +
  #geom_vline(xintercept = 2003, colour = "aquamarine3", linetype = "dashed", size = 1.3) +
  labs(title = "", x = "Year", y = "Cumulative EAS count") +
  theme_classic() +
  theme(
    axis.title = element_text(size = 16),       # Mida dels títols dels eixos
    axis.text = element_text(size = 14),        # Mida del text dels eixos
    axis.title.x = element_text(size = 18),     # Mida del títol de l'eix x
    axis.title.y = element_text(size = 18),     # Mida del títol de l'eix y
    axis.text.x = element_text(size = 14),      # Mida del text de l'eix x
    axis.text.y = element_text(size = 14)       # Mida del text de l'eix y
  )


# EAS per any tot junt
ggplot(nIAS_acumulat, aes(x = FirstRecord, y = total_observacions)) +
  geom_line(size=1.2) +
  scale_x_continuous(limits = c(1800, 2020)) +
  geom_vline(xintercept = 2005, colour = "coral3", linetype = "dashed", size = 1.3) +
  #geom_vline(xintercept = 2003, colour = "aquamarine3", linetype = "dashed", size = 1.3) +
  labs(title = "Europe", x = "Year", y = "Cumulative EAS count") +
  theme_light()


#Acumulat per country
# Calcular el nombre acumulat d'IAS per any i país
nIAS_acumulat_paisos <- nIAS %>%
  group_by(Country, FirstRecord) %>%
  summarise(total_observacions = n()) %>%
  arrange(Country, FirstRecord) %>%
  mutate(cumulative_sum = cumsum(total_observacions))

# Crear gràfics de línia acumulativa per cada país
plots_acc <- list()
for (regio in unique(nIAS_acumulat_paisos$Country)) {
  plot <- ggplot(subset(nIAS_acumulat_paisos, Country == regio), aes(x = FirstRecord, y = cumulative_sum)) +
    geom_line() + 
    scale_x_continuous(limits = c(1800, 2020)) +
    geom_vline(xintercept = 1995, colour = "coral3", linetype = "dashed", size = 1.3) +
    geom_vline(xintercept = 2003, colour = "aquamarine3", linetype = "dashed", size = 1.3) +
    labs(title = regio, x = "Year", y = "Cumulative IAS count") +
    theme_minimal() +
    theme(axis.title.x = element_blank(), axis.title.y = element_blank(), axis.text.x = element_blank())
  plots_acc[[regio]] <- plot
}

q = gridExtra::grid.arrange(grobs = plots_acc, ncol = 5)



### Sup4. Mgmt policies per country ####
df <- read.csv("Brian data_scripts/EU_managementscore_NRP.csv", header=TRUE, stringsAsFactors=FALSE)
df <- filter(df, Name != "Luxembourg" & Name != "Malta")

df_long <- select(df, -c("Name","Member.State","Reactive.Score","Proactive.Score","TOTAL" )) %>%
  pivot_longer(cols = everything(), names_to = "mesura", values_to = "value") %>%
  group_by(mesura, value) %>%
  summarise(num = n()) %>%
  arrange(mesura, value)
df_long$value = as.factor(df_long$value)

ggplot(df_long, aes(x = mesura, fill = value)) +
  geom_bar(position = "fill", stat = "count") +
  scale_fill_manual(values = c( "#838383","#CCDBE3", "#A6CEE3","#338FB4" )) +  # Assigna colors específics
  labs(x = "Variable", y = "Percentatge", fill = "Value") +
  theme_bw()





# create a dataset
specie <- c(rep("sorgho" , 3) , rep("poacee" , 3) , rep("banana" , 3) , rep("triticum" , 3) )
condition <- rep(c("normal" , "stress" , "Nitrogen") , 4)
value <- abs(rnorm(12 , 0 , 15))
data <- data.frame(specie,condition,value)

# Stacked + percent
ggplot(data, aes(fill=condition, y=value, x=specie)) + 
  geom_bar(position="fill", stat="identity")
