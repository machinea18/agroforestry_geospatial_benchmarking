library(terra)
studysites <- vect("C:/Users/am1355/OneDrive - University of Leicester/Publications/Thesis/ch2/data/studysites_extra.gpkg")

#landcover maps
studysites$Type[which(studysites$Type == "Woodpasture")] <- "SP"
#removing anything too young (2020)
studysites <- studysites[-which(studysites$Name %in% 
                                  studysites$Name[which(studysites$Planted>2020)]),]
studysites <- makeValid(studysites)

#rasters
CORINE <- rast("C:/Users/am1355/OneDrive - University of Leicester/misc/landcovs/CORINE_2018.tif")
ODSE <- rast("C:/Users/am1355/OneDrive - University of Leicester/misc/landcovs/ODSE_2020.tif")
OSMLU <- rast("C:/Users/am1355/OneDrive - University of Leicester/misc//OSMLU/OSMLU.tif")
UKCEH <- rast("C:/Users/am1355/OneDrive - University of Leicester/misc/UKCEH_2023/UKCEH.tif")
#trees
TCD10m <- rast("C:/Users/am1355/OneDrive - University of Leicester/misc/trees/tree10m2.tif")
TCD100m <- rast("C:/Users/am1355/OneDrive - University of Leicester/misc/trees/tree100m2.tif")
ETH <- rast("C:/Users/am1355/OneDrive - University of Leicester/misc/trees/ETH_CHM_2020.tif")
PS <- rast("C:/Users/am1355/OneDrive - University of Leicester/misc/trees/PS_trees")
#note the rdata has been saved so that this reprojection does not need to be done again

#pixel based results
pixel_results <- data.frame(Type = NA, Planted = NA, 
                            Name = NA, CORINE = NA, ODSE = NA,
                            OSMLU = NA, UKCEH = NA, TCD10m = 1, TCD100m = 1,
                            ETH = 1, CHM = 1, PS =1, SWF = 1, TOW = 1,
                            DF =1 , DF_trained =1, COuntry = NA)


for(i in 1:length(studysites)){
#rewriting all of the rasters
  CHM <- rast(paste("C:/Users/am1355/OneDrive - University of Leicester/misc/trees/meta_CHM/",
                    meta_names[which(study_names == studysites$Name[i])], 
                    sep = ""))
  CORINE_tmp <- resample(CORINE, CHM,
                         method = "near")
  ODSE_tmp <- resample(ODSE, CHM,
                       method = "near")
  OSMLU_tmp <- resample(OSMLU, CHM,
                        method = "near")
  UKCEH_tmp <- resample(UKCEH, CHM,
                        method = "near")
  TCD10m_tmp <- resample(TCD10m, CHM,
                         method = "near")
  TCD100m_tmp <- resample(TCD100m, CHM,
                          method = "near")
  ETH_tmp <- resample(ETH, CHM,
                      method = "near")
  PS_tmp <- project(PS, CHM, method = "near")
  CHM2 <- CHM
  values(CHM2) <- 0
  #getting the polygons
  #for vectors
  #TOW
  TOW <- vect("C:/Users/am1355/OneDrive - University of Leicester/misc/TOW/TOW_all.gpkg",
              extent = studysites[i,])
  TOW <- rasterize(TOW, CHM2)
  #SWF
  SWF <- vect("C:/Users/am1355/OneDrive - University of Leicester/misc/trees/swf.gpkg",
              extent = studysites[i,])
  SWF <- rasterize(SWF, CHM2)
  #DF
  DF <- vect("C:/Users/am1355/OneDrive - University of Leicester/misc/trees/trees_extra.gpkg",
             extent = studysites[i,])
  #DF <- erase(DF)#to remove overlapping parts
  DF <- rasterize(DF, CHM2) 
  DF2 <- vect("C:/Users/am1355/OneDrive - University of Leicester/misc/trees/DF_trees_trained2.gpkg",
              extent = studysites[i,])
  #DF2 <- erase(DF2)
  DF2 <- rasterize(DF2, CHM2)
  #getting these together
  tmp <- data.frame(Type = studysites$Type[i], Planted = studysites$Planted[i], 
                    Name = studysites$Name[i], 
                    CORINE = extract(CORINE_tmp, studysites[i,],
                                                                ID = FALSE),
                    ODSE = extract(ODSE_tmp, studysites[i,],
                                   ID = FALSE),
                    OSMLU = extract(OSMLU_tmp, studysites[i,],
                                    ID = FALSE), 
                    UKCEH = extract(UKCEH_tmp, studysites[i,],
                                    ID = FALSE), 
                    TCD10m = extract(TCD10m_tmp, studysites[i,],
                                     ID = FALSE), 
                    TCD100m = extract(TCD100m_tmp, studysites[i,],
                                      ID = FALSE),
                    ETH = extract(ETH_tmp, studysites[i,],
                                  ID = FALSE), 
                    CHM = extract(CHM, studysites[i,],
                                  ID = FALSE),
                    PS = extract(PS_tmp, studysites[i,],
                                  ID = FALSE), 
                    SWF = extract(SWF, studysites[i,],
                                  ID = FALSE),
                    TOW = extract(TOW, studysites[i,],
                                  ID = FALSE),
                    DF = extract(DF, studysites[i,],
                                 ID = FALSE),
                    DF_trained = extract(DF2, studysites[i,],
                                         ID = FALSE),
                    Country = studysites$Country[i])
  #remaming
  names(tmp) <- names(pixel_results)
  #binding
  pixel_results <- rbind(pixel_results, tmp)
}

#removing first line
pixel_results2 <- pixel_results[-1,]
#changing NAs in SWF, TOW, and DF to 0
pixel_results2$SWF[is.na(pixel_results2$SWF)] <- 0
pixel_results2$TOW[is.na(pixel_results2$TOW)] <- 0
pixel_results2$DF[is.na(pixel_results2$DF)] <- 0
pixel_results2$DF_trained[is.na(pixel_results2$DF_trained)] <- 0

#setting factors 
pixel_results2$CORINE <- factor(pixel_results2$CORINE,
       levels = c(2,7,11,12,18,20,21,23,
                  24,25,26,41),
       labels = c("Other", "Other", "Artificial Vegetation", "Arable",
                  "Pasture", "Arable",
                  "Arable", "Forest", "Forest", 
                  "Forest", "Grass", "Other"))
pixel_results2$ODSE <- factor(pixel_results2$ODSE,
                              levels = c(1,5, 8,9, 13, 15,16,17,
                                         18,19,21,27,28),
                              labels = c("Other", "Other", "Artificial Vegetation", "Arable","Orchard", 
                                         "Pasture", "Forest", "Forest", 
                                         "Grass", "Moore", "Forest", "Wetland",
                                         "Wetland"))
pixel_results2$OSMLU <- factor(pixel_results2$OSMLU,
                               levels = c(5,11, 12, 13, 14, 21,
                                          22, 23, 31, 32, 33, 41, 50,51),
                               labels = c("Other", "Other",
                                          "Other", "Other",
                                          "Artificial Vegetation",
                                          "Arable", "Orchard", "Pasture",
                                          "Forest", "Shrub", "Other", "Wetland",
                                          "Grass", "Moore"))
pixel_results2$UKCEH <- factor(pixel_results2$UKCEH, 
                               levels = c(1:11, 20, 21),
                               labels = c("Forest", "Forest", "Arable",
                                          "Pasture", "Grass", "Grass", "Grass",
                                          "Wetland", "Shrub", "Grass", "Wetland",
                                          "Other", "Other"))

#defining colour palettes
CORINE_cols <- c("#828282", "black", "#732600", "#998100", "#006600",
                 "#00ff00")
ODSE_cols <- c("#828282", "black", "#732600", "#58d5b6", "#998100", "#006600",
               "#00ff00", "#cb2ee3", "#141fe9")
UKCEH_cols <- c("#006600","#732600",  "#998100", "#00ff00", "#4d95ee",
                "#141fe9", "#828282")
OSMLU_cols <- c("#828282", "black", "#732600", "#58d5b6",  "#998100", "#006600",
                "#141fe9", "#4d95ee", "#00ff00", "#cb2ee3")

#putting these together:
library(ggplot2)
library(ggpubr)
library(shadowtext)

plot_A <- ggplot(data = pixel_results2, aes(fill = UKCEH, x = Type)) +
  geom_bar(position = "fill") +
  theme_minimal()+
  guides(fill=guide_legend(nrow=2)) +
  geom_shadowtext(stat='count', 
                  aes(label = scales::percent(..count../tapply(..count.., ..x.., sum)[..x..],
                                              accuracy = 0.1)), 
                  position = position_fill(vjust = .5), size = 3) +
  scale_fill_manual(name = "UKCEH", values = UKCEH_cols) +
  theme(legend.position = "top",
        axis.text.y=element_blank(), 
        axis.title.y = element_blank(),
        axis.ticks.y=element_blank(),
        axis.title.x = element_blank(),
        text = element_text(size = 12),
        axis.line = element_blank(),
        panel.grid = element_blank(),
        legend.title=element_blank(),
        plot.title = element_text(hjust = 0.5)) +
  ggtitle("UKCEH")

plot_B <- ggplot(data = pixel_results2, aes(fill = CORINE, x = Type)) +
  geom_bar(position = "fill") +
  theme_minimal()+
  guides(fill=guide_legend(nrow=2)) +
  geom_shadowtext(stat='count', 
                  aes(label =scales::percent(..count../tapply(..count.., ..x.., sum)[..x..],
                                             accuracy = 0.1)), 
                  position = position_fill(vjust = .5), size = 3) +
  scale_fill_manual(name = "CORINE", values = CORINE_cols) +
  theme(legend.position = "top",
        axis.text.y=element_blank(), 
        axis.title.y = element_blank(),
        axis.ticks.y=element_blank(),
        axis.title.x = element_blank(),
        text = element_text(size = 12),
        axis.line = element_blank(),
        panel.grid = element_blank(),
        legend.title=element_blank(),
        plot.title = element_text(hjust = 0.5)) +
  ggtitle("CORINE")

plot_C <- ggplot(data = pixel_results2, aes(fill = ODSE, x = Type)) +
  geom_bar(position = "fill") +
  theme_minimal()+
  guides(fill=guide_legend(nrow=2)) +
  geom_shadowtext(stat='count', 
                  aes(label =scales::percent(..count../tapply(..count.., ..x.., sum)[..x..],
                                             accuracy = 0.1)), 
                  position = position_fill(vjust = .5), size = 3) +
  scale_fill_manual(name = "ODSE", values = ODSE_cols) +
  theme(legend.position = "top",
        axis.text.y=element_blank(), 
        axis.title.y = element_blank(),
        axis.ticks.y=element_blank(),
        axis.title.x = element_blank(),
        text = element_text(size = 12),
        axis.line = element_blank(),
        panel.grid = element_blank(),
        legend.title=element_blank(),
        plot.title = element_text(hjust = 0.5)) +
  ggtitle("ODSE-LU")
plot_D <- ggplot(data = pixel_results2, aes(fill = OSMLU, x = Type)) +
  geom_bar(position = "fill",
           show.legend = TRUE) +
  theme_minimal()+
  guides(fill=guide_legend(nrow=2)) +
  geom_shadowtext(stat='count', 
                  aes(label =scales::percent(..count../tapply(..count.., ..x.., sum)[..x..],
                                             accuracy = 0.1)), 
                  position = position_fill(vjust = .5), size = 3) +
  scale_fill_manual(name = "OSMLU", values = OSMLU_cols, drop = FALSE) +
  theme(legend.position = "top",
        axis.text.y=element_blank(), 
        axis.title.y = element_blank(),
        axis.ticks.y=element_blank(),
        axis.title.x = element_blank(),
        text = element_text(size = 12),
        axis.line = element_blank(),
        panel.grid = element_blank(),
        legend.title=element_blank(),
        plot.title = element_text(hjust = 0.5)) +
  ggtitle("OSMLU")

#adding together
ggarrange(plot_A, plot_B, plot_C, plot_D,
          ncol =2, nrow =2, common.legend = TRUE, labels = c("A", "B",
                                            "C", "D"),
          legend.grob = get_legend(plot_D),
          legend = "bottom")

ggsave(filename = "C:/Users/am1355/OneDrive - University of Leicester/Publications/Thesis/ch2/figures/landcovs2_reviewers.pdf",
       width = 15, height = 15, units = "cm", dpi = 1000)
#need pdf so i can alter it in adobe later

#now doing the treecover stuff over time



#parcel based
   parcel_results <- data.frame(CORINE = rep(NA, length(studysites)),
                               ODSE = NA,
                               OSMLU = NA,
                               UKCEH = NA,
                               TCD10m = NA,
                               TCD100m = NA,
                               ETH = 1,
                               PS = 1,
                               TOW = 1,
                               SWF = 1,
                               CHM = 1,
                               bluesky = 1,
                               DF = 1,
                               DF_trained = 1,
                               Type = NA,
                               Name = NA,
                               Country= NA,
                               Planted = 1)
  for(i in 1:length(studysites)) {
    parcel_results$Type[i] <- studysites$Type[i]
    parcel_results$Name[i] <- studysites$Name[i]
    parcel_results$Country[i] <- studysites$Country[i]
    parcel_results$Planted[i] <- studysites$Planted[i]
    
    #using a negative buffer
    area <- buffer(studysites[i,], width = -5)
    parcel_results$CORINE[i] <- names(sort(-table(extract(CORINE, area, ID = FALSE))))[1]
    parcel_results$ODSE[i] <- names(sort(-table(extract(ODSE, area, ID = FALSE))))[1]
    parcel_results$OSMLU[i] <- names(sort(-table(extract(OSMLU, area, ID = FALSE))))[1]
    parcel_results$UKCEH[i] <- names(sort(-table(extract(UKCEH, area, ID = FALSE))))[1]
    #trees
    parcel_results$TCD10m[i] <- zonal(TCD10m, area, weights = TRUE)
    parcel_results$TCD100m[i] <- zonal(TCD100m, area, weights = TRUE)
    parcel_results$ETH[i] <- (sum(as.numeric(extract(ETH, area, ID = FALSE)>10))/length(unlist(
      extract(ETH, area, ID = FALSE))))*100
    parcel_results$PS[i] <- (sum(as.numeric(extract(PS, area, ID = FALSE)>=10))/length(unlist(
      extract(PS, area, ID = FALSE))))*100
    #for CHM
    CHM <- rast(paste("C:/Users/am1355/OneDrive - University of Leicester/misc/trees/meta_CHM/",
                      meta_names[which(study_names == studysites$Name[i])], 
                      sep = ""))
    
    #parcel_results$CHM[i] <- zonal(CHM, area, weights = TRUE)
    parcel_results$CHM[i] <- (sum(as.numeric(extract(CHM, area, ID = FALSE)>=3))/length(unlist(
      extract(CHM, area, ID = FALSE))))*100
    #for vectors
    #TOW
    TOW <- vect("C:/Users/am1355/OneDrive - University of Leicester/misc/TOW/TOW_all.gpkg",
         extent = ext(area))
    parcel_results$TOW[i] <- (sum(expanse(terra::intersect(TOW, area)))/expanse(area))*100
    #SWF
    SWF <- vect("C:/Users/am1355/OneDrive - University of Leicester/misc/trees/swf.gpkg",
                extent = ext(area))
    parcel_results$SWF[i] <- (sum(expanse(terra::intersect(SWF, area)))/expanse(area))*100
    #DF
    DF <- vect("C:/Users/am1355/OneDrive - University of Leicester/misc/trees/trees_extra.gpkg",
              extent = ext(area))
    DF <- erase(DF) #to remove overlapping parts
    parcel_results$DF[i] <- (sum(expanse(terra::intersect(DF, area)))/expanse(area))*100
    DF2 <- vect("C:/Users/am1355/OneDrive - University of Leicester/misc/trees/DF_trees_trained2.gpkg",
                extent = ext(area))
    DF2 <- erase(DF2)
    parcel_results$DF_trained[i] <- (sum(expanse(terra::intersect(DF2, area)))/expanse(area))*100
    #bluesky
    bluesky <- vect("C:/Users/am1355/OneDrive - University of Leicester/misc/trees/bluesky_NTM_full.gpkg",
                    extent = ext(area))
    parcel_results$bluesky[i] <- (sum(expanse(terra::intersect(bluesky, area)))/expanse(area))*100
  }
  #setting numeric
   parcel_results$Planted <- as.numeric(parcel_results$Planted)
   parcel_results$TCD10m <- as.numeric(parcel_results$TCD10m)
   parcel_results$TCD100m <- as.numeric(parcel_results$TCD100m)
   parcel_results$ETH <- as.numeric(parcel_results$ETH)
   parcel_results$CHM <- as.numeric(parcel_results$CHM)
   parcel_results$PS <- as.numeric(parcel_results$PS)
   parcel_results$TOW <- as.numeric(parcel_results$TOW)
   parcel_results$SWF <- as.numeric(parcel_results$SWF)
   parcel_results$DF <- as.numeric(parcel_results$DF)
   parcel_results$DF_trained <- as.numeric(parcel_results$DF_trained)

#getting the plots of treecover over time in SA and SP sites
   library(ggplot2)
   library(ggpubr)
   #TCD10m
TCD10m_plot <- ggplot(data = parcel_results[which(parcel_results$Type %in% c("SA", "SP")),],
       aes(x = Planted, y = TCD10m)) +
  geom_point() +
  stat_smooth(method = "loess", se = FALSE, col = "red") +
  ylim(0,100) +
  geom_point(size = 3, col = 'black', pch = 21, aes(fill = TCD10m > 5)) +
  scale_fill_manual(values = c('grey', 'white'))+
  theme_bw()+
  theme(axis.line = element_blank(),
        panel.grid = element_blank(),
        axis.title.x = element_blank(),
        legend.position = 'None') +
  ylab("TCD\n10m (%)") +
  facet_wrap(~Type) +
  geom_hline(yintercept=5, linetype="dashed", 
             color = "black", size=0.5, alpha = 0.5)
#TD100m
TCD100m_plot <- ggplot(data = parcel_results[which(parcel_results$Type %in% c("SA", "SP")),],
       aes(x = Planted, y = TCD100m)) +
  geom_point() +
  stat_smooth(method = "loess", se = FALSE, col = "red") +
  ylim(0,100) +
  geom_point(size = 3, col = 'black', pch = 21, aes(fill = TCD100m > 5)) +
  scale_fill_manual(values = c('grey', 'white'))+
  theme_bw()+
  theme(axis.line = element_blank(),
        panel.grid = element_blank(),
        axis.title.x = element_blank(),
        legend.position = 'None') +
  ylab("TCD\n100m (%)") +
  facet_wrap(~Type) +
  geom_hline(yintercept=5, linetype="dashed", 
             color = "black", size=0.5, alpha = 0.5)
#ETH
ETH_plot <- ggplot(data = parcel_results[which(parcel_results$Type %in% c("SA", "SP")),],
                       aes(x = Planted, y = ETH)) +
  geom_point() +
  stat_smooth(method = "loess", se = FALSE, col = "red") +
  #ylim(0,100) +
  geom_point(size = 3, col = 'black', pch = 21, aes(fill = ETH > 5)) +
  scale_fill_manual(values = c('grey', 'white'))+
  theme_bw()+
  theme(axis.line = element_blank(),
        panel.grid = element_blank(),
        axis.title.x = element_blank(),
        legend.position = 'None') +
  ylab("ETH - CHM\n(%)") +
  facet_wrap(~Type) +
  geom_hline(yintercept=5, linetype="dashed", 
             color = "black", size=0.5, alpha = 0.5)
#Meta-CHM
Meta_plot <- ggplot(data = parcel_results[which(parcel_results$Type %in% c("SA", "SP")),],
                       aes(x = Planted, y = CHM)) +
  geom_point() +
  stat_smooth(method = "loess", se = FALSE, col = "red") +
  ylim(0,100) +
  geom_point(size = 3, col = 'black', pch = 21, aes(fill = CHM > 5)) +
  scale_fill_manual(values = c('grey', 'white'))+
  theme_bw()+
  theme(axis.line = element_blank(),
        panel.grid = element_blank(),
        legend.position = 'None',
        axis.title.x = element_blank()) +
  ylab("Meta - CHM\n(%)") +
  facet_wrap(~Type) +
  geom_hline(yintercept=5, linetype="dashed", 
             color = "black", size=0.5, alpha = 0.5)
#Planetscope
PS_plot <- ggplot(data = parcel_results[which(parcel_results$Type %in% c("SA", "SP")),],
                  aes(x = Planted, y = PS)) +
  geom_point() +
  stat_smooth(method = "loess", se = FALSE, col = "red") +
  ylim(0,100) +
  geom_point(size = 3, col = 'black', pch = 21, aes(fill = PS > 5)) +
  scale_fill_manual(values = c('grey', 'white'))+
  theme_bw()+
  theme(axis.line = element_blank(),
        panel.grid = element_blank(),
        axis.title.x = element_blank(),
        legend.position = 'None') +
  ylab("PS-CHM\n(%)") +
  facet_wrap(~Type) +
  geom_hline(yintercept=5, linetype="dashed", 
             color = "black", size=0.5, alpha = 0.5)
#TOW
TOW_plot <- ggplot(data = parcel_results[which(parcel_results$Type %in% c("SA", "SP") &
                                                 parcel_results$Country == "England"),],
                    aes(x = Planted, y = TOW)) + #note needs to only include points in england due to coverage
  geom_point() +
  stat_smooth(method = "loess", se = FALSE, col = "red") +
  ylim(0,100) +
  geom_point(size = 3, col = 'black', pch = 21, aes(fill = TOW > 5)) +
  scale_fill_manual(values = c('grey', 'white'))+
  theme_bw()+
  theme(axis.line = element_blank(),
        panel.grid = element_blank(),
        axis.title.x = element_blank(),
        legend.position = 'None') +
  ylab("TOW\n(%)") +
  facet_wrap(~Type) +
  geom_hline(yintercept=5, linetype="dashed", 
             color = "black", size=0.5, alpha = 0.5)
#SWF
SWF_plot <- ggplot(data = parcel_results[which(parcel_results$Type %in% c("SA", "SP")),],
                   aes(x = Planted, y = SWF)) +
  geom_point() +
  stat_smooth(method = "loess", se = FALSE, col = "red") +
  ylim(0,100) +
  geom_point(size = 3, col = 'black', pch = 21, aes(fill = SWF >5)) +
  scale_fill_manual(values = c('grey', 'white'))+
  theme_bw()+
  theme(axis.line = element_blank(),
        panel.grid = element_blank(),
        axis.title.x = element_blank(),
        legend.position = 'None') +
  ylab("SWF\n(%)") +
  facet_wrap(~Type) +
  geom_hline(yintercept=5, linetype="dashed", 
             color = "black", size=0.5, alpha = 0.5)
#NTM
NTM_plot <- ggplot(data = parcel_results[which(parcel_results$Type %in% c("SA", "SP") &
                                                 parcel_results$Country != "Northern Ireland"),],
                  aes(x = Planted, y = bluesky)) +
  geom_point() +
  stat_smooth(method = "loess", se = FALSE, col = "red") +
  ylim(0,100) +
  geom_point() +
  theme_bw()+
  theme(axis.line = element_blank(),
        panel.grid = element_blank(),
        axis.title.x = element_blank()) +
  ylab("NTM\n(%)") +
  facet_wrap(~Type) +
  geom_hline(yintercept=5, linetype="dashed", 
             color = "black", size=0.5, alpha = 0.5)
#DF
DF_plot <- ggplot(data = parcel_results[which(parcel_results$Type %in% c("SA", "SP")),],
                   aes(x = Planted, y = DF)) +
  geom_point() +
  stat_smooth(method = "loess", se = FALSE, col = "red") +
  ylim(0,100) +
  geom_point(size = 3, col = 'black', pch = 21, aes(fill = DF > 5)) +
  scale_fill_manual(values = c('grey', 'white'))+
  theme_bw()+
  theme(axis.line = element_blank(),
        panel.grid = element_blank(),
        axis.title.x = element_blank(),
        legend.position = 'None') +
  ylab("DeepForest\n(%)") +
  facet_wrap(~Type) +
  geom_hline(yintercept=5, linetype="dashed", 
             color = "black", size=0.5, alpha = 0.5)
#DF-trained
DF_trained_plot <- ggplot(data = parcel_results[which(parcel_results$Type %in% c("SA", "SP")),],
                  aes(x = Planted, y = DF_trained)) +
  geom_point() +
  stat_smooth(method = "loess", se = FALSE, col = "red") +
  ylim(0,100) +
  geom_point(size = 3, col = 'black', pch = 21, aes(fill = DF_trained > 5)) +
  scale_fill_manual(values = c('grey', 'white'))+
  theme_bw()+
  theme(axis.line = element_blank(),
        panel.grid = element_blank(),
        axis.title.x = element_blank(),
        legend.position = 'None') +
  ylab("DF-trained\n(%)") +
  facet_wrap(~Type) +
  geom_hline(yintercept=5, linetype="dashed", 
             color = "black", size=0.5, alpha = 0.5)
   
#arranging these together
ggarrange(TCD10m_plot, TCD100m_plot, ETH_plot, Meta_plot, PS_plot,
          SWF_plot, TOW_plot,
          DF_plot, DF_trained_plot,
          ncol = 2, nrow = 5, labels = c("A", "B", "C", "D", "E", "F", "G",
                                         "H", "I"))

#note currently spot empty for a bluesky map. Awaiting data
ggsave(filename = "C:/Users/am1355/OneDrive - University of Leicester/Publications/Thesis/ch2/figures/treecovs_age2.png",
       width = 21, height = 32/2, units = "cm", dpi = 600)

#treecover with averages for CHMs
av_heights <- data.frame(Type = studysites$Type, Planted = studysites$Planted, 
                         ETH = NA, PS = NA, Meta = NA)
for(i in 1:nrow(av_heights)) {
  #for CHM
  CHM <- rast(paste("C:/Users/am1355/OneDrive - University of Leicester/misc/trees/meta_CHM/",
                    meta_names[which(study_names == studysites$Name[i])], 
                    sep = ""))
  av_heights$ETH[i] <- zonal(ETH, studysites[i,], fun = "mean", na.rm = TRUE)
  av_heights$PS[i] <- mean(unlist(extract(PS, studysites[i,], ID = FALSE)), 
                           na.rm = TRUE)
  av_heights$Meta[i] <- zonal(CHM, studysites[i,], fun = "mean", na.rm = TRUE)
  
}
av_heights$ETH <- as.numeric(av_heights$ETH)
av_heights$PS <- as.numeric(av_heights$PS)
av_heights$Meta <- as.numeric(av_heights$Meta)
av_heights$Planted <- as.numeric(av_heights$Planted)

#plotting these out now
#ETH
ETH_plot2 <- ggplot(data = av_heights[which(av_heights$Type %in% c("SA", "SP")),],
                   aes(x = Planted, y = ETH)) +
  geom_point() +
  stat_smooth(method = "loess", se = FALSE, col = "red") +
  ylim(-5,20) +
  xlim(1990, 2023) +
  geom_point() +
  theme_bw()+
  theme(axis.line = element_blank(),
        panel.grid = element_blank(),
        axis.title.x = element_blank()) +
  ylab("ETH - CHM\n(m)") +
  facet_wrap(~Type) +
  geom_hline(yintercept=mean(av_heights$ETH[which(av_heights$Type == "AC")]), linetype="dashed", 
             color = "brown", size=0.5, alpha = 0.9) +
  annotate("rect", xmin = -Inf, xmax = Inf, ymin = mean(av_heights$ETH[which(av_heights$Type == "AC")])-
             sd(av_heights$ETH[which(av_heights$Type == "AC")]), ymax = mean(av_heights$ETH[which(av_heights$Type == "AC")])+
             sd(av_heights$ETH[which(av_heights$Type == "AC")]),
           alpha = 0.5, fill = "brown")
  
#PS
PS_plot2 <- ggplot(data = av_heights[which(av_heights$Type %in% c("SA", "SP")),],
                    aes(x = Planted, y = PS)) +
  geom_point() +
  stat_smooth(method = "loess", se = FALSE, col = "red") +
  ylim(-5,130) +
  xlim(1990, 2023) +
  geom_point() +
  theme_bw()+
  theme(axis.line = element_blank(),
        panel.grid = element_blank(),
        axis.title.x = element_blank()) +
  ylab("PS - CHM\n(m)") +
  facet_wrap(~Type) +
  geom_hline(yintercept=mean(av_heights$PS[which(av_heights$Type == "AC")]), linetype="dashed", 
             color = "brown", size=0.5, alpha = 0.9) +
  annotate("rect", xmin = -Inf, xmax = Inf, ymin = mean(av_heights$PS[which(av_heights$Type == "AC")])-
             sd(av_heights$PS[which(av_heights$Type == "AC")]), ymax = mean(av_heights$PS[which(av_heights$Type == "AC")])+
             sd(av_heights$PS[which(av_heights$Type == "AC")]),
           alpha = 0.5, fill = "brown")
#Meta
Meta_plot2 <- ggplot(data = av_heights[which(av_heights$Type %in% c("SA", "SP")),],
                   aes(x = Planted, y = Meta)) +
  geom_point() +
  stat_smooth(method = "loess", se = FALSE, col = "red") +
  ylim(-0.5,8) +
  xlim(1990, 2023) +
  geom_point() +
  theme_bw()+
  theme(axis.line = element_blank(),
        panel.grid = element_blank(),
        axis.title.x = element_blank()) +
  ylab("Meta - CHM\n(m)") +
  facet_wrap(~Type) +
  geom_hline(yintercept=mean(av_heights$Meta[which(av_heights$Type == "AC")]), linetype="dashed", 
             color = "brown", size=0.5, alpha = 0.9) +
  annotate("rect", xmin = -Inf, xmax = Inf, ymin = mean(av_heights$Meta[which(av_heights$Type == "AC")])-
             sd(av_heights$Meta[which(av_heights$Type == "AC")]), ymax = mean(av_heights$Meta[which(av_heights$Type == "AC")])+
             sd(av_heights$Meta[which(av_heights$Type == "AC")]),
           alpha = 0.5, fill = "brown")
#adding these together for the appendix
ggarrange(ETH_plot2, PS_plot2, Meta_plot2, labels = c("A", "B", "C"),
          ncol = 1, align = "hv")

ggsave(filename = "C:/Users/am1355/OneDrive - University of Leicester/Publications/Thesis/ch2/figures/treecovs_age_CHM2.png",
       width = 21, height = 20, units = "cm", dpi = 600)

##weighted kappa calculation, uses same code as omissions and comission to start

parcel_results <- data.frame(CORINE = NA,
                             ODSE = NA,
                             OSMLU = NA,
                             UKCEH = NA,
                             TCD10m = NA,
                             TCD100m = NA,
                             ETH = 1,
                             PS = 1,
                             TOW = 1,
                             SWF = 1,
                             CHM = 1,
                             NTM = 1,
                             DF = 1,
                             DF_trained = 1,
                             Type = NA,
                             Name = NA,
                             Country= NA,
                             Planted = 1,
                             overlap_a = 1)

#parcel calculation, now using UKCEH or OSMM maps
for(i in 1:length(studysites)) {
  if(studysites$Country[i] == "Northern Ireland") {
    parcels <- vect("C:/Users/am1355/OneDrive - University of Leicester/misc/UKCEH_2023/lcm-2023-vec_6003876/BNG.gpkg",
                    extent = ext(studysites[i,]))
    #getting only intersecting ones
    parcels <- parcels[!relate(parcels, studysites[i,], "disjoint"),]
  } else {
    parcels <- vect("C:/Users/am1355/OneDrive - University of Leicester/misc/OSMM_studysites/OSM_studysites_extra.gpkg",
                    extent = ext(studysites[i,]))
    #intersections
    parcels <- parcels[!relate(parcels, studysites[i,], "disjoint"),]
  }
  for(j in 1:length(parcels)) {
    temp <- parcel_results[1,]
    temp$overlap_a <- expanse(terra::intersect(parcels[j,], studysites[i,]))
    area <- buffer(parcels[j,], width = 0)
    area2 <- buffer(parcels[j,], width = -10) # for the treecover analsis
    #other stuff
    temp$Name <- studysites$Name[i]
    temp$Country <- studysites$Country[i]
    temp$Type <- studysites$Type[i]
    temp$Planted <- studysites$Planted[i]
    if(length(expanse(area)) != 0) {
      #getting the majority of the landcovs
      temp$CORINE <- names(sort(-table(extract(CORINE, area, ID = FALSE))))[1]
      temp$ODSE <- names(sort(-table(extract(ODSE, area, ID = FALSE))))[1]
      temp$OSMLU <- names(sort(-table(extract(OSMLU, area, ID = FALSE))))[1]
      temp$UKCEH <- names(sort(-table(extract(UKCEH, area, ID = FALSE))))[1]
      
      #getting the treecovs
      #the vectors
      if(length(area2) != 0){
      trees <- vect("C:/Users/am1355/OneDrive - University of Leicester/misc/TOW/TOW_all.gpkg",
                    extent = ext(area2))
      trees_SWF <- vect("C:/Users/am1355/OneDrive - University of Leicester/misc/trees/swf.gpkg",
                        extent = ext(area2))
      DF <- vect("C:/Users/am1355/OneDrive - University of Leicester/misc/trees/trees_extra.gpkg",
                 extent = ext(area2))
      DF <- erase(DF) #need to do this due to overlaps
      DF2 <- vect("C:/Users/am1355/OneDrive - University of Leicester/misc/trees/DF_trees_trained2.gpkg",
                  extent = ext(area2))
      DF2 <- erase(DF2)
      #bluesky
      NTM <- vect("C:/Users/am1355/OneDrive - University of Leicester/misc/trees/bluesky_NTM_full.gpkg",
                  extent = ext(area2))
      #meta
      meta_trees <- rast(paste("C:/Users/am1355/OneDrive - University of Leicester/misc/trees/meta_CHM/",
                               meta_names[which(study_names == 
                                                  studysites$Name[i])], 
                               sep = ""))
      #finally the treecovs
      temp$TCD10m <- unlist(zonal(TCD10m, area2, weights = TRUE))
      temp$TCD100m <- unlist(zonal(TCD100m, area2, weights = TRUE))
      temp$ETH <- (sum(as.numeric(extract(ETH, area2, ID = FALSE)>=10))/length(unlist(
        extract(ETH, area, ID = FALSE))))*100
      #temp$ETH <- unlist(zonal(ETH, area2, weights = TRUE))
      temp$CHM <- (sum(as.numeric(extract(meta_trees, area2, ID = FALSE)>=3))/length(unlist(
        extract(meta_trees, area2, ID = FALSE))))*100
      #PS-CHM
      temp$PS <- (sum(as.numeric(extract(PS, area2, ID = FALSE)>=10))/length(unlist(
        extract(meta_trees, area2, ID = FALSE))))*100
      #temp$CHM <- unlist(zonal(meta_trees, area2, weights = TRUE))
      temp$TOW <- (sum(expanse(terra::intersect(trees, area2)))/expanse(area2))*100
      temp$NTM <- (sum(expanse(terra::intersect(NTM, area2)))/expanse(area2))*100
      temp$SWF <- (sum(expanse(terra::intersect(trees_SWF, area2)))/expanse(area2))*100
      temp$DF <- (sum(expanse(terra::intersect(DF, area2)))/expanse(area2))*100
      temp$DF_trained <- (sum(expanse(terra::intersect(DF2, area2)))/expanse(area2))*100
      
      #parcel_results <- rbind(parcel_results, temp)
    } }
    parcel_results <- rbind(parcel_results, temp)
  }
}
parcel_results2 <- parcel_results[-1,]
#changing names
parcel_results2$CORINE <- factor(parcel_results2$CORINE,
                                 levels = c(2,7,11,12,18,20,21,23,
                                            24,25,26,41),
                                 labels = c("Other", "Other", "Artificial Vegetation", "Arable",
                                            "Pasture", "Arable",
                                            "Arable", "Forest", "Forest", 
                                            "Forest", "Grass", "Other"))
parcel_results2$ODSE <- factor(parcel_results2$ODSE,
                               levels = c(1,5, 8,9, 13, 15,16,17,
                                          18,19,21,27,28),
                               labels = c("Other", "Other", "Artificial Vegetation", "Arable","Orchard", 
                                          "Pasture", "Forest", "Forest", 
                                          "Grass", "Moore", "Forest", "Wetland",
                                          "Wetland"))
parcel_results2$OSMLU <- factor(parcel_results2$OSMLU,
                                levels = c(5,11, 12, 13, 14, 21,
                                           22, 23, 31, 32, 33, 41, 50,51),
                                labels = c("Other", "Other",
                                           "Other", "Other",
                                           "Artificial Vegetation",
                                           "Arable", "Orchard", "Pasture",
                                           "Forest", "Shrub", "Other", "Wetland",
                                           "Grass", "Moore"))
parcel_results2$UKCEH <- factor(parcel_results2$UKCEH, 
                                levels = c(1:11, 20, 21),
                                labels = c("Forest", "Forest", "Arable",
                                           "Pasture", "Grass", "Grass", "Grass",
                                           "Wetland", "Shrub", "Grass", "Wetland",
                                           "Other", "Other"))
#getting a second type
parcel_results2$Type_simp <- NA
parcel_results2$Type_simp[parcel_results2$Type %in% c("SA", "SP")] <- "AF"
parcel_results2$Type_simp[!(parcel_results2$Type %in% c("SA", "SP"))] <- "C"
#setting out numbers
#treecovs n order TCD10m 100m, ETH, CHM, PS, SWFm TOW, NTM,DF, DF-trained
treecov_nums <- rep(c(5,6,7,11,8,10,9,12,13,14),4)
#ladncovs in order of UKCEH, CORINE< ODSE, OSMLU
landcov_nums <- c(rep(4,10), rep(1,10),
                  rep(2,10), rep(3,10))

kappas_array <- data.frame(landcov = rep(NA, length(treecov_nums)), 
                           treecov = NA, kappa = NA)
kappas_array$landcov <- c(rep("UKCEH",10), rep("CORINE",10),
                          rep("ODSE-LU",10), rep("OSM-LU",10))
kappas_array$treecov <- rep(c("TCD 10m", "TCD 100m",
                              "ETH-CHM", "Meta-CHM",
                              "PS-CHM", "SWF", "TOW",
                              "NTM", "DF", "DF-trained"),4)
#setting a custom function for a weighted kappa
weighted_kappa <- function(rater1, rater2, weights) {
  stopifnot(length(rater1) == length(rater2), length(weights) == length(rater1))
  
  # normalize weights
  w <- weights / sum(weights)
  
  # categories
  cats <- c("C", "AF")
  
  # observed agreement
  P_o <- sum(w * (rater1 == rater2))
  
  # expected agreement
  p1 <- sapply(cats, function(k) sum(w * (rater1 == k)))
  p2 <- sapply(cats, function(k) sum(w * (rater2 == k)))
  P_e <- sum(p1 * p2)
  
  # kappa
  kappa <- (P_o - P_e) / (1 - P_e)
  return(kappa)
}
#trying a balanced accuracy metric instead here
weighted_balanced_accuracy <- function(true, pred, weights) {
  stopifnot(length(true) == length(pred), length(weights) == length(true))
  classes <- union(unique(true), unique(pred))
  
  recalls <- sapply(classes, function(k) {
    # Weighted true positives
    tp <- sum(weights[true == k & pred == k])
    # Weighted total actuals for class k
    total_actual <- sum(weights[true == k])
    if (total_actual == 0) return(NA)
    tp / total_actual
  })
  
  mean(recalls, na.rm = TRUE)
}
#weighred MCC now
weighted_mcc <- function(true, pred, weights) {
  stopifnot(length(true) == length(pred), length(pred) == length(weights))
  
  # Convert to factors with consistent levels
  true <- factor(true)
  pred <- factor(pred, levels = levels(true))
  if (length(levels(true)) != 2) stop("Binary labels required.")
  
  # Extract class labels
  pos <- levels(true)[1]
  neg <- levels(true)[2]
  
  TP <- sum(weights[true == pos & pred == pos])
  TN <- sum(weights[true == neg & pred == neg])
  FP <- sum(weights[true == neg & pred == pos])
  FN <- sum(weights[true == pos & pred == neg])
  
  num <- (TP * TN) - (FP * FN)
  den <- sqrt((TP + FP) * (TP + FN) * (TN + FP) * (TN + FN))
  
  if (den == 0) return(NA_real_)
  num / den
}
for(i in 1:nrow(kappas_array)) {
  #note i need to do something different for the TOW and NTM
  if(kappas_array$treecov[i] == "NTM") {
    parcel_results3 <- parcel_results2[which(parcel_results2$Country != "Northern Ireland"),]
    preds <- rep("C", nrow(parcel_results3))
    preds[which(parcel_results3[,treecov_nums[i]] >= 5 &
                  parcel_results3[,landcov_nums[i]] %in% c("Pasture", "Arable"))] <- "AF"
    kappas_array$kappa[i] <- weighted_kappa(parcel_results3$Type_simp, preds,
                                            parcel_results3$overlap_a)
  } else {
    if(kappas_array$treecov[i] == "TOW") {
      parcel_results3 <- parcel_results2[which(parcel_results2$Country == "England"),]
      preds <- rep("C", nrow(parcel_results3))
      preds[which(parcel_results3[,treecov_nums[i]] >= 5 &
                    parcel_results3[,landcov_nums[i]] %in% c("Pasture", "Arable"))] <- "AF"
      kappas_array$kappa[i] <- weighted_kappa(parcel_results3$Type_simp, preds,
                                              parcel_results3$overlap_a)
    } else {
      #getting list of predicted
      preds <- rep("C", nrow(parcel_results2))
      #setting agroforesty sites
      preds[which(parcel_results2[,treecov_nums[i]] >= 5 &
                    parcel_results2[,landcov_nums[i]] %in% c("Pasture", "Arable"))] <- "AF"
      kappas_array$kappa[i] <- weighted_kappa(parcel_results2$Type_simp, preds,
                                              parcel_results2$overlap_a)
      #note i need to do something different for the
    }
  }

}

#for mature kappas
kappas_mat_array <- data.frame(landcov = rep(NA, length(treecov_nums)), 
                           treecov = NA, kappa = NA)
kappas_mat_array$landcov <- c(rep("UKCEH",10), rep("CORINE",10),
                          rep("ODSE-LU",10), rep("OSM-LU",10))
kappas_mat_array$treecov <- rep(c("TCD 100m", "TCD 10m",
                              "ETH-CHM", "Meta-CHM",
                              "PS-CHM", "SWF", "TOW",
                              "NTM", "DF", "DF-trained"),4)
parcel_results3 <- parcel_results2[which(parcel_results2$Planted <= 2005 |
                                           is.na(parcel_results2$Planted)),]
#note we are only removing the agroforestry fields, not the controls in these areas
for(i in 1:nrow(kappas_mat_array)) {
  #note i need to do something different for the TOW and NTM
  if(kappas_mat_array$treecov[i] == "NTM") {
    parcel_results4 <- parcel_results3[which(parcel_results3$Country != "Northern Ireland"),]
    preds <- rep("C", nrow(parcel_results4))
    preds[which(parcel_results4[,treecov_nums[i]] >= 5 &
                  parcel_results4[,landcov_nums[i]] %in% c("Pasture", "Arable"))] <- "AF"
    kappas_mat_array$kappa[i] <- weighted_kappa(parcel_results4$Type_simp, preds,
                                            parcel_results4$overlap_a)
  } else {
    if(kappas_mat_array$treecov[i] == "TOW") {
      parcel_results4 <- parcel_results3[which(parcel_results3$Country == "England"),]
      preds <- rep("C", nrow(parcel_results4))
      preds[which(parcel_results4[,treecov_nums[i]] >= 5 &
                    parcel_results4[,landcov_nums[i]] %in% c("Pasture", "Arable"))] <- "AF"
      kappas_mat_array$kappa[i] <- weighted_kappa(parcel_results4$Type_simp, preds,
                                              parcel_results4$overlap_a)
    } else {
      #getting list of predicted
      preds <- rep("C", nrow(parcel_results3))
      #setting agroforesty sites
      preds[which(parcel_results3[,treecov_nums[i]] >= 5 &
                    parcel_results3[,landcov_nums[i]] %in% c("Pasture", "Arable"))] <- "AF"
      kappas_mat_array$kappa[i] <- weighted_kappa(parcel_results3$Type_simp, preds,
                                              parcel_results3$overlap_a)
      #note i need to do something different for the
    }
  }
  
}


#getting array
accuracy_array <- data.frame(landcov = rep(NA, length(treecov_nums)), 
                           treecov = NA, accuracy = NA)
accuracy_array$landcov <- c(rep("UKCEH",10), rep("CORINE",10),
                          rep("ODSE-LU",10), rep("OSM-LU",10))
accuracy_array$treecov <- rep(c("TCD 10m", "TCD 100m",
                              "ETH-CHM", "Meta-CHM",
                              "PS-CHM", "SWF", "TOW",
                              "NTM", "DF", "DF-trained"),4)
#for mature accuracy
accuracy_mat_array <- data.frame(landcov = rep(NA, length(treecov_nums)), 
                               treecov = NA, kappa = NA)
accuracy_mat_array$landcov <- c(rep("UKCEH",10), rep("CORINE",10),
                              rep("ODSE-LU",10), rep("OSM-LU",10))
accuracy_mat_array$treecov <- rep(c("TCD 10m", "TCD 100m",
                                  "ETH-CHM", "Meta-CHM",
                                  "PS-CHM", "SWF", "TOW",
                                  "NTM", "DF", "DF-trained"),4)
parcel_results3 <- parcel_results2[which(parcel_results2$Planted <= 2005 |
                                           is.na(parcel_results2$Planted)),]
#now calculating
for(i in 1:nrow(accuracy_array)) {
  #note i need to do something different for the TOW and NTM
  if(accuracy_array$treecov[i] == "NTM") {
    parcel_results3 <- parcel_results2[which(parcel_results2$Country != "Northern Ireland"),]
    preds <- rep("C", nrow(parcel_results3))
    preds[which(parcel_results3[,treecov_nums[i]] >= 5 &
                  parcel_results3[,landcov_nums[i]] %in% c("Pasture", "Arable"))] <- "AF"
    accuracy_array$accuracy[i] <- weighted_balanced_accuracy(parcel_results3$Type_simp, preds,
                                            parcel_results3$overlap_a)
  } else {
    if(accuracy_array$treecov[i] == "TOW") {
      parcel_results3 <- parcel_results2[which(parcel_results2$Country == "England"),]
      preds <- rep("C", nrow(parcel_results3))
      preds[which(parcel_results3[,treecov_nums[i]] >= 5 &
                    parcel_results3[,landcov_nums[i]] %in% c("Pasture", "Arable"))] <- "AF"
      accuracy_array$accuracy[i] <- weighted_balanced_accuracy(parcel_results3$Type_simp, preds,
                                              parcel_results3$overlap_a)
    } else {
      #getting list of predicted
      preds <- rep("C", nrow(parcel_results2))
      #setting agroforesty sites
      preds[which(parcel_results2[,treecov_nums[i]] >= 5 &
                    parcel_results2[,landcov_nums[i]] %in% c("Pasture", "Arable"))] <- "AF"
      accuracy_array$accuracy[i] <- weighted_balanced_accuracy(parcel_results2$Type_simp, preds,
                                              parcel_results2$overlap_a)
      #note i need to do something different for the
    }
  }
  
}
#for the mature sites only
parcel_results3 <- parcel_results2[which(parcel_results2$Planted <= 2005 |
                                           is.na(parcel_results2$Planted)),]
for(i in 1:nrow(accuracy_mat_array)) {
  #note i need to do something different for the TOW and NTM
  if(accuracy_mat_array$treecov[i] == "NTM") {
    parcel_results4 <- parcel_results3[which(parcel_results3$Country != "Northern Ireland"),]
    preds <- rep("C", nrow(parcel_results4))
    preds[which(parcel_results4[,treecov_nums[i]] >= 5 &
                  parcel_results4[,landcov_nums[i]] %in% c("Pasture", "Arable"))] <- "AF"
    accuracy_mat_array$accuracy[i] <- weighted_balanced_accuracy(parcel_results4$Type_simp, preds,
                                                parcel_results4$overlap_a)
  } else {
    if(accuracy_mat_array$treecov[i] == "TOW") {
      parcel_results4 <- parcel_results3[which(parcel_results3$Country == "England"),]
      preds <- rep("C", nrow(parcel_results4))
      preds[which(parcel_results4[,treecov_nums[i]] >= 5 &
                    parcel_results4[,landcov_nums[i]] %in% c("Pasture", "Arable"))] <- "AF"
      accuracy_mat_array$accuracy[i] <- weighted_balanced_accuracy(parcel_results4$Type_simp, preds,
                                                  parcel_results4$overlap_a)
    } else {
      #getting list of predicted
      preds <- rep("C", nrow(parcel_results3))
      #setting agroforesty sites
      preds[which(parcel_results3[,treecov_nums[i]] >= 5 &
                    parcel_results3[,landcov_nums[i]] %in% c("Pasture", "Arable"))] <- "AF"
      accuracy_mat_array$accuracy[i] <- weighted_balanced_accuracy(parcel_results3$Type_simp, preds,
                                                  parcel_results3$overlap_a)
      #note i need to do something different for the
    }
  }
  
}

#MCC now
mcc_array <- data.frame(landcov = rep(NA, length(treecov_nums)), 
                             treecov = NA, mcc = NA)
mcc_array$landcov <- c(rep("UKCEH",10), rep("CORINE",10),
                            rep("ODSE-LU",10), rep("OSM-LU",10))
mcc_array$treecov <- rep(c("TCD 10m", "TCD 100m",
                                "ETH-CHM", "Meta-CHM",
                                "PS-CHM", "SWF", "TOW",
                                "NTM", "DF", "DF-trained"),4)
#for mature mcc
mcc_mat_array <- data.frame(landcov = rep(NA, length(treecov_nums)), 
                                 treecov = NA, mcc = NA)
mcc_mat_array$landcov <- c(rep("UKCEH",10), rep("CORINE",10),
                                rep("ODSE-LU",10), rep("OSM-LU",10))
mcc_mat_array$treecov <- rep(c("TCD 10m", "TCD 100m",
                                    "ETH-CHM", "Meta-CHM",
                                    "PS-CHM", "SWF", "TOW",
                                    "NTM", "DF", "DF-trained"),4)

#now calculating
for(i in 1:nrow(mcc_array)) {
  #note i need to do something different for the TOW and NTM
  if(mcc_array$treecov[i] == "NTM") {
    parcel_results3 <- parcel_results2[which(parcel_results2$Country != "Northern Ireland"),]
    preds <- rep("C", nrow(parcel_results3))
    preds[which(parcel_results3[,treecov_nums[i]] >= 5 &
                  parcel_results3[,landcov_nums[i]] %in% c("Pasture", "Arable"))] <- "AF"
    mcc_array$mcc[i] <- weighted_mcc(parcel_results3$Type_simp, preds,
                                                             parcel_results3$overlap_a)
  } else {
    if(mcc_array$treecov[i] == "TOW") {
      parcel_results3 <- parcel_results2[which(parcel_results2$Country == "England"),]
      preds <- rep("C", nrow(parcel_results3))
      preds[which(parcel_results3[,treecov_nums[i]] >= 5 &
                    parcel_results3[,landcov_nums[i]] %in% c("Pasture", "Arable"))] <- "AF"
      mcc_array$mcc[i] <- weighted_mcc(parcel_results3$Type_simp, preds,
                                                               parcel_results3$overlap_a)
    } else {
      #getting list of predicted
      preds <- rep("C", nrow(parcel_results2))
      #setting agroforesty sites
      preds[which(parcel_results2[,treecov_nums[i]] >= 5 &
                    parcel_results2[,landcov_nums[i]] %in% c("Pasture", "Arable"))] <- "AF"
      mcc_array$mcc[i] <- weighted_mcc(parcel_results2$Type_simp, preds,
                                                               parcel_results2$overlap_a)
      #note i need to do something different for the
    }
  }
  
}
#for the mature sites only
parcel_results3 <- parcel_results2[which(parcel_results2$Planted <= 2005 |
                                           is.na(parcel_results2$Planted)),]
for(i in 1:nrow(mcc_mat_array)) {
  #note i need to do something different for the TOW and NTM
  if(mcc_mat_array$treecov[i] == "NTM") {
    parcel_results4 <- parcel_results3[which(parcel_results3$Country != "Northern Ireland"),]
    preds <- rep("C", nrow(parcel_results4))
    preds[which(parcel_results4[,treecov_nums[i]] >= 5 &
                  parcel_results4[,landcov_nums[i]] %in% c("Pasture", "Arable"))] <- "AF"
    mcc_mat_array$mcc[i] <- weighted_mcc(parcel_results4$Type_simp, preds,
                                                                 parcel_results4$overlap_a)
  } else {
    if(mcc_mat_array$treecov[i] == "TOW") {
      parcel_results4 <- parcel_results3[which(parcel_results3$Country == "England"),]
      preds <- rep("C", nrow(parcel_results4))
      preds[which(parcel_results4[,treecov_nums[i]] >= 5 &
                    parcel_results4[,landcov_nums[i]] %in% c("Pasture", "Arable"))] <- "AF"
      mcc_mat_array$mcc[i] <- weighted_mcc(parcel_results4$Type_simp, preds,
                                                                   parcel_results4$overlap_a)
    } else {
      #getting list of predicted
      preds <- rep("C", nrow(parcel_results3))
      #setting agroforesty sites
      preds[which(parcel_results3[,treecov_nums[i]] >= 5 &
                    parcel_results3[,landcov_nums[i]] %in% c("Pasture", "Arable"))] <- "AF"
      mcc_mat_array$mcc[i] <- weighted_mcc(parcel_results3$Type_simp, preds,
                                                                   parcel_results3$overlap_a)
      #note i need to do something different for the
    }
  }
  
}
#pixel based balanced accuracies
thresholds <- rep(c(5,5,10,3,10,1,1,1,1), 4)
#treecovs n order TCD10m 100m, ETH, CHM, PS, SWFm TOW, NTM,DF, DF-trained
treecov_nums <- rep(c(8,9,10,11,12,13,14,15,16),4)
#ladncovs in order of UKCEH, CORINE< ODSE, OSMLU
landcov_nums <- c(rep(7,9), rep(4,9),
                  rep(5,9), rep(6,9))
pixel_accuracy_array <- data.frame(landcov = rep(NA, length(treecov_nums)), 
                               treecov = NA, accuracy = NA)
pixel_accuracy_array$landcov <- c(rep("UKCEH",9), rep("CORINE",9),
                            rep("ODSE-LU",9), rep("OSM-LU",9))
pixel_accuracy_array$treecov <- rep(c("TCD 10m", "TCD 100m",
                                "ETH-CHM", "Meta-CHM",
                                "PS-CHM", "SWF", "TOW",
                                "DF", "DF-trained"),4)

#simplifying 
pixel_results2$Type2 <- "C"
pixel_results2$Type2[which(pixel_results2$Type == "SA" |
                             pixel_results2$Type == "SP" )] <- "AF"
library(caret)
for(i in 1:nrow(pixel_accuracy_array)) {
  #note i need to do something different for the TOW and NTM
  if(pixel_accuracy_array$treecov[i] == "NTM") {

  } else {
    if(pixel_accuracy_array$treecov[i] == "TOW") {
      pixel_results3 <- pixel_results2[which(pixel_results2$COuntry == "England"),]
      preds <- rep("C", nrow(pixel_results3))
      preds[which(pixel_results3[,treecov_nums[i]] >= thresholds[i] &
                    pixel_results3[,landcov_nums[i]] %in% c("Pasture", "Arable"))] <- "AF"
      pixel_accuracy_array$accuracy[i] <- (sensitivity(reference = factor(pixel_results3$Type2),
                                                              data = factor(preds)) +
                                             specificity(reference = factor(pixel_results3$Type2),
                                                                data = factor(preds)))/2
    } else {
      #getting list of predicted
      preds <- rep("C", nrow(pixel_results2))
      #setting agroforesty sites
      preds[which(pixel_results2[,treecov_nums[i]] >= thresholds[i] &
                    pixel_results2[,landcov_nums[i]] %in% c("Pasture", "Arable"))] <- "AF"
      pixel_accuracy_array$accuracy[i] <- (sensitivity(reference = factor(pixel_results2$Type2),
                                                    data = factor(preds)) +
                                             specificity(reference = factor(pixel_results2$Type2),
                                                                data = factor(preds)))/2
      #note i need to do something different for the
    }
  }
  
}
#now for mature accuracy
pixel_results3 <- pixel_results2[which(pixel_results2$Planted <= 2005 |
                                           is.na(pixel_results2$Planted)),]

pixel_mat_accuracy_array <- data.frame(landcov = rep(NA, length(treecov_nums)), 
                                   treecov = NA, accuracy = NA)
pixel_mat_accuracy_array$landcov <- c(rep("UKCEH",9), rep("CORINE",9),
                                  rep("ODSE-LU",9), rep("OSM-LU",9))
pixel_mat_accuracy_array$treecov <- rep(c("TCD 10m", "TCD 100m",
                                      "ETH-CHM", "Meta-CHM",
                                      "PS-CHM", "SWF", "TOW",
                                      "DF", "DF-trained"),4)

for(i in 1:nrow(pixel_mat_accuracy_array)) {
  #note i need to do something different for the TOW and NTM
  if(pixel_mat_accuracy_array$treecov[i] == "NTM") {
    
  } else {
    if(pixel_mat_accuracy_array$treecov[i] == "TOW") {
      pixel_results4 <- pixel_results3[which(pixel_results3$COuntry == "England"),]
      preds <- rep("C", nrow(pixel_results4))
      preds[which(pixel_results4[,treecov_nums[i]] >= thresholds[i] &
                    pixel_results4[,landcov_nums[i]] %in% c("Pasture", "Arable"))] <- "AF"
      pixel_mat_accuracy_array$accuracy[i] <- (sensitivity(reference = factor(pixel_results4$Type2),
                                                       data = factor(preds)) +
                                             specificity(reference = factor(pixel_results4$Type2),
                                                         data = factor(preds)))/2
    } else {
      #getting list of predicted
      preds <- rep("C", nrow(pixel_results3))
      #setting agroforesty sites
      preds[which(pixel_results3[,treecov_nums[i]] >= thresholds[i] &
                    pixel_results3[,landcov_nums[i]] %in% c("Pasture", "Arable"))] <- "AF"
      pixel_mat_accuracy_array$accuracy[i] <- (sensitivity(reference = factor(pixel_results3$Type2),
                                                       data = factor(preds)) +
                                             specificity(reference = factor(pixel_results3$Type2),
                                                         data = factor(preds)))/2
      #note i need to do something different for the
    }
  }
  
}
#for the kappa now
pixel_kappa_array <- data.frame(landcov = rep(NA, length(treecov_nums)), 
                                   treecov = NA, kappa = NA)
pixel_kappa_array$landcov <- c(rep("UKCEH",9), rep("CORINE",9),
                                  rep("ODSE-LU",9), rep("OSM-LU",9))
pixel_kappa_array$treecov <- rep(c("TCD 10m", "TCD 100m",
                                      "ETH-CHM", "Meta-CHM",
                                      "PS-CHM", "SWF", "TOW",
                                      "DF", "DF-trained"),4)

for(i in 1:nrow(pixel_kappa_array)) {
  #note i need to do something different for the TOW and NTM
  if(pixel_kappa_array$treecov[i] == "NTM") {
    
  } else {
    if(pixel_kappa_array$treecov[i] == "TOW") {
      pixel_results3 <- pixel_results2[which(pixel_results2$COuntry == "England"),]
      preds <- rep("C", nrow(pixel_results3))
      preds[which(pixel_results3[,treecov_nums[i]] >= thresholds[i] &
                    pixel_results3[,landcov_nums[i]] %in% c("Pasture", "Arable"))] <- "AF"
      pixel_kappa_array$kappa[i] <- weighted_kappa(pixel_results3$Type2, preds, rep(1, length(preds)))
    } else {
      #getting list of predicted
      preds <- rep("C", nrow(pixel_results2))
      #setting agroforesty sites
      preds[which(pixel_results2[,treecov_nums[i]] >= thresholds[i] &
                    pixel_results2[,landcov_nums[i]] %in% c("Pasture", "Arable"))] <- "AF"
      pixel_kappa_array$kappa[i] <- weighted_kappa(pixel_results2$Type2, preds, rep(1, length(preds)))
      #note i need to do something different for the
    }
  }
  
}
#now for mature kappa
pixel_results3 <- pixel_results2[which(pixel_results2$Planted <= 2005 |
                                         is.na(pixel_results2$Planted)),]

pixel_mat_kappa_array <- data.frame(landcov = rep(NA, length(treecov_nums)), 
                                       treecov = NA, accuracy = NA)
pixel_mat_kappa_array$landcov <- c(rep("UKCEH",9), rep("CORINE",9),
                                      rep("ODSE-LU",9), rep("OSM-LU",9))
pixel_mat_kappa_array$treecov <- rep(c("TCD 10m", "TCD 100m",
                                          "ETH-CHM", "Meta-CHM",
                                          "PS-CHM", "SWF", "TOW",
                                          "DF", "DF-trained"),4)

for(i in 1:nrow(pixel_mat_kappa_array)) {
  #note i need to do something different for the TOW and NTM
  if(pixel_mat_kappa_array$treecov[i] == "NTM") {
    
  } else {
    if(pixel_mat_kappa_array$treecov[i] == "TOW") {
      pixel_results4 <- pixel_results3[which(pixel_results3$COuntry == "England"),]
      preds <- rep("C", nrow(pixel_results4))
      preds[which(pixel_results4[,treecov_nums[i]] >= thresholds[i] &
                    pixel_results4[,landcov_nums[i]] %in% c("Pasture", "Arable"))] <- "AF"
      pixel_mat_kappa_array$accuracy[i] <- weighted_kappa(pixel_results4$Type2, preds, rep(1, length(preds)))
    } else {
      #getting list of predicted
      preds <- rep("C", nrow(pixel_results3))
      #setting agroforesty sites
      preds[which(pixel_results3[,treecov_nums[i]] >= thresholds[i] &
                    pixel_results3[,landcov_nums[i]] %in% c("Pasture", "Arable"))] <- "AF"
      pixel_mat_kappa_array$accuracy[i] <- weighted_kappa(pixel_results3$Type2, preds, rep(1, length(preds)))
      #note i need to do something different for the
    }
  }
  
}

#pixel MCC
pixel_mcc_array <- data.frame(landcov = rep(NA, length(treecov_nums)), 
                                treecov = NA, mcc = NA)
pixel_mcc_array$landcov <- c(rep("UKCEH",9), rep("CORINE",9),
                               rep("ODSE-LU",9), rep("OSM-LU",9))
pixel_mcc_array$treecov <- rep(c("TCD 10m", "TCD 100m",
                                   "ETH-CHM", "Meta-CHM",
                                   "PS-CHM", "SWF", "TOW",
                                   "DF", "DF-trained"),4)

for(i in 1:nrow(pixel_mcc_array)) {
  #note i need to do something different for the TOW and NTM
  if(pixel_mcc_array$treecov[i] == "NTM") {
    
  } else {
    if(pixel_mcc_array$treecov[i] == "TOW") {
      pixel_results3 <- pixel_results2[which(pixel_results2$COuntry == "England"),]
      preds <- rep("C", nrow(pixel_results3))
      preds[which(pixel_results3[,treecov_nums[i]] >= thresholds[i] &
                    pixel_results3[,landcov_nums[i]] %in% c("Pasture", "Arable"))] <- "AF"
      pixel_mcc_array$mcc[i] <- weighted_mcc(pixel_results3$Type2, preds, rep(1, length(preds)))
    } else {
      #getting list of predicted
      preds <- rep("C", nrow(pixel_results2))
      #setting agroforesty sites
      preds[which(pixel_results2[,treecov_nums[i]] >= thresholds[i] &
                    pixel_results2[,landcov_nums[i]] %in% c("Pasture", "Arable"))] <- "AF"
      pixel_mcc_array$mcc[i] <- weighted_mcc(pixel_results2$Type2, preds, rep(1, length(preds)))
      #note i need to do something different for the
    }
  }
  
}
#now for mature mcc
pixel_results3 <- pixel_results2[which(pixel_results2$Planted <= 2005 |
                                         is.na(pixel_results2$Planted)),]

pixel_mat_mcc_array <- data.frame(landcov = rep(NA, length(treecov_nums)), 
                                    treecov = NA, accuracy = NA)
pixel_mat_mcc_array$landcov <- c(rep("UKCEH",9), rep("CORINE",9),
                                   rep("ODSE-LU",9), rep("OSM-LU",9))
pixel_mat_mcc_array$treecov <- rep(c("TCD 10m", "TCD 100m",
                                       "ETH-CHM", "Meta-CHM",
                                       "PS-CHM", "SWF", "TOW",
                                       "DF", "DF-trained"),4)

for(i in 1:nrow(pixel_mat_mcc_array)) {
  #note i need to do something different for the TOW and NTM
  if(pixel_mat_mcc_array$treecov[i] == "NTM") {
    
  } else {
    if(pixel_mat_mcc_array$treecov[i] == "TOW") {
      pixel_results4 <- pixel_results3[which(pixel_results3$COuntry == "England"),]
      preds <- rep("C", nrow(pixel_results4))
      preds[which(pixel_results4[,treecov_nums[i]] >= thresholds[i] &
                    pixel_results4[,landcov_nums[i]] %in% c("Pasture", "Arable"))] <- "AF"
      pixel_mat_mcc_array$accuracy[i] <- weighted_mcc(pixel_results4$Type2, preds, rep(1, length(preds)))
    } else {
      #getting list of predicted
      preds <- rep("C", nrow(pixel_results3))
      #setting agroforesty sites
      preds[which(pixel_results3[,treecov_nums[i]] >= thresholds[i] &
                    pixel_results3[,landcov_nums[i]] %in% c("Pasture", "Arable"))] <- "AF"
      pixel_mat_mcc_array$accuracy[i] <- weighted_mcc(pixel_results3$Type2, preds, rep(1, length(preds)))
      #note i need to do something different for the
    }
  }
  
}



#plotting these out now
#removing bluesky

#accuracy_array <- accuracy_array[-(which(accuracy_array$treecov == "NTM")),]
#accuracy_mat_array <- accuracy_mat_array[-(which(accuracy_mat_array$treecov == "NTM"))]
# Heatmap
#accuracy
parcel_all <- ggplot( accuracy_array[-(which(accuracy_array$treecov == "NTM")),], 
                      aes(x = landcov, y = treecov, fill = accuracy)) +
  geom_tile(color = "white", linewidth = 0.5) +
  geom_text(aes(label = sprintf("%.2f", accuracy)), color = "black", size = 3) +
  scale_fill_viridis_c(limits = c(0,1), option = "plasma") +
  theme_minimal(base_size = 12) +
  labs(
    x = "Land Cover Map",
    y = "Tree Cover Source",
    fill = "Balanced\nAccuracy"
  ) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    panel.grid = element_blank(),
    plot.title = element_text(hjust = 0.5)
  ) +
  ggtitle("Parcel-based")
#kappa
parcel_all2 <- ggplot( kappas_array[-(which(kappas_array$treecov == "NTM")),], 
                      aes(x = landcov, y = treecov, fill = kappa)) +
  geom_tile(color = "white", linewidth = 0.5) +
  geom_text(aes(label = sprintf("%.2f", kappa)), color = "black", size = 3) +
  scale_fill_viridis_c(limits = c(-1,1), option = "plasma") +
  theme_minimal(base_size = 12) +
  labs(
    x = "Land Cover Map",
    y = "Tree Cover Source",
    fill = "Kappa"
  ) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    panel.grid = element_blank(),
    plot.title = element_text(hjust = 0.5)
  ) +
  ggtitle("Parcel-based")
#mcc
parcel_all3 <- ggplot( mcc_array[-(which(mcc_array$treecov == "NTM")),], 
                       aes(x = landcov, y = treecov, fill = mcc)) +
  geom_tile(color = "white", linewidth = 0.5) +
  geom_text(aes(label = sprintf("%.2f", mcc)), color = "black", size = 3) +
  scale_fill_viridis_c(limits = c(-1,1), option = "plasma") +
  theme_minimal(base_size = 12) +
  labs(
    x = "Land Cover Map",
    y = "Tree Cover Source",
    fill = "MCC"
  ) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    panel.grid = element_blank(),
    plot.title = element_text(hjust = 0.5)
  ) +
  ggtitle("Parcel-based")

#for the mature sites
#accuracy
parcel_mat <- ggplot(accuracy_mat_array[-(which(accuracy_mat_array$treecov == "NTM")),], 
                     aes(x = landcov, y = treecov, fill = accuracy)) +
  geom_tile(color = "white", linewidth = 0.5) +
  geom_text(aes(label = sprintf("%.2f", accuracy)), color = "black", size = 3) +
  scale_fill_viridis_c(limits = c(0,1), option = "plasma") +
  theme_minimal(base_size = 12) +
  labs(
    x = "Land Cover Map",
    y = "Tree Cover Source",
    fill = "Balanced\nAccuracy"
  ) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    panel.grid = element_blank(),
    plot.title = element_text(hjust = 0.5)
  ) +
  ggtitle("Mature Parcel-based")
#kappa
parcel_mat2 <- ggplot(kappas_mat_array[-(which(kappas_mat_array$treecov == "NTM")),], 
                     aes(x = landcov, y = treecov, fill = kappa)) +
  geom_tile(color = "white", linewidth = 0.5) +
  geom_text(aes(label = sprintf("%.2f", kappa)), color = "black", size = 3) +
  scale_fill_viridis_c(limits = c(-1,1), option = "plasma") +
  theme_minimal(base_size = 12) +
  labs(
    x = "Land Cover Map",
    y = "Tree Cover Source",
    fill = "Kappa"
  ) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    panel.grid = element_blank(),
    plot.title = element_text(hjust = 0.5)
  ) +
  ggtitle("Mature Parcel-based")
#MCC
parcel_mat3 <- ggplot(mcc_mat_array[-(which(mcc_mat_array$treecov == "NTM")),], 
                      aes(x = landcov, y = treecov, fill = mcc)) +
  geom_tile(color = "white", linewidth = 0.5) +
  geom_text(aes(label = sprintf("%.2f", mcc)), color = "black", size = 3) +
  scale_fill_viridis_c(limits = c(-1,1), option = "plasma") +
  theme_minimal(base_size = 12) +
  labs(
    x = "Land Cover Map",
    y = "Tree Cover Source",
    fill = "MCC"
  ) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    panel.grid = element_blank(),
    plot.title = element_text(hjust = 0.5)
  ) +
  ggtitle("Mature Parcel-based")


#pixel
pixel_all <-  ggplot(pixel_accuracy_array, aes(x = landcov, y = treecov, fill = accuracy)) +
  geom_tile(color = "white", linewidth = 0.5) +
  geom_text(aes(label = sprintf("%.2f", accuracy)), color = "black", size = 3) +
  scale_fill_viridis_c(limits = c(0,1), option = "plasma") +
  theme_minimal(base_size = 12) +
  labs(
    x = "Land Cover Map",
    y = "Tree Cover Source",
    fill = "Balanced\nAccuracy"
  ) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    panel.grid = element_blank(),plot.title = element_text(hjust = 0.5),
    legend.title=element_blank()
  ) +
  ggtitle("Pixel-based")
#kappa
pixel_all2 <-  ggplot(pixel_kappa_array, aes(x = landcov, y = treecov, fill = kappa)) +
  geom_tile(color = "white", linewidth = 0.5) +
  geom_text(aes(label = sprintf("%.2f", kappa)), color = "black", size = 3) +
  scale_fill_viridis_c(limits = c(-1,1), option = "plasma") +
  theme_minimal(base_size = 12) +
  labs(
    x = "Land Cover Map",
    y = "Tree Cover Source",
    fill = "Kappa"
  ) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    panel.grid = element_blank(),plot.title = element_text(hjust = 0.5)
  ) +
  ggtitle("Pixel-based")
#mcc
pixel_all3 <-  ggplot(pixel_mcc_array, aes(x = landcov, y = treecov, fill = mcc)) +
  geom_tile(color = "white", linewidth = 0.5) +
  geom_text(aes(label = sprintf("%.2f", mcc)), color = "black", size = 3) +
  scale_fill_viridis_c(limits = c(-1,1), option = "plasma") +
  theme_minimal(base_size = 12) +
  labs(
    x = "Land Cover Map",
    y = "Tree Cover Source",
    fill = "MCC"
  ) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    panel.grid = element_blank(),plot.title = element_text(hjust = 0.5)
  ) +
  ggtitle("Pixel-based")

#mature
pixel_mat <-  ggplot(pixel_mat_accuracy_array, aes(x = landcov, y = treecov, fill = accuracy)) +
  geom_tile(color = "white", linewidth = 0.5) +
  geom_text(aes(label = sprintf("%.2f", accuracy)), color = "black", size = 3) +
  scale_fill_viridis_c(limits = c(0,1), option = "plasma") +
  theme_minimal(base_size = 12) +
  labs(
    x = "Land Cover Map",
    y = "Tree Cover Source",
    fill = "Balanced\nAccuracy"
  ) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    panel.grid = element_blank(),
    plot.title = element_text(hjust = 0.5),
    legend.title=element_blank()
  ) +
  ggtitle("Mature Pixel-based")
#kappa
pixel_mat2 <-  ggplot(pixel_mat_kappa_array, aes(x = landcov, y = treecov, fill = accuracy)) +
  geom_tile(color = "white", linewidth = 0.5) +
  geom_text(aes(label = sprintf("%.2f", accuracy)), color = "black", size = 3) +
  scale_fill_viridis_c(limits = c(-1,1), option = "plasma") +
  theme_minimal(base_size = 12) +
  labs(
    x = "Land Cover Map",
    y = "Tree Cover Source",
    fill = "Kappa"
  ) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    panel.grid = element_blank(),
    plot.title = element_text(hjust = 0.5)
  ) +
  ggtitle("Mature Pixel-based")
#mcc
pixel_mat3 <-  ggplot(pixel_mat_mcc_array, aes(x = landcov, y = treecov, fill = accuracy)) +
  geom_tile(color = "white", linewidth = 0.5) +
  geom_text(aes(label = sprintf("%.2f", accuracy)), color = "black", size = 3) +
  scale_fill_viridis_c(limits = c(-1,1), option = "plasma") +
  theme_minimal(base_size = 12) +
  labs(
    x = "Land Cover Map",
    y = "Tree Cover Source",
    fill = "MCC"
  ) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    panel.grid = element_blank(),
    plot.title = element_text(hjust = 0.5)
  ) +
  ggtitle("Mature Pixel-based")






ggarrange(pixel_all, pixel_mat, parcel_all, parcel_mat, 
          common.legend = TRUE,
          labels = c("A", "B", "C", "D"))


ggsave(filename = "C:/Users/am1355/OneDrive - University of Leicester/Publications/Thesis/ch2/figures/accuracy2.jpeg",
       width = 21, height = 21, units = "cm", dpi = 600)

#trying a long table with it all together
full_results <- pixel_accuracy_array
full_results$Type <- "Pixel-based"
full_results<- rbind(full_results, data.frame(pixel_mat_accuracy_array, 
                                              Type = "Mature Pixel-based"))
full_results<- rbind(full_results, data.frame(accuracy_array[-(which(accuracy_array$treecov == "NTM")),], 
                                              Type = "Parcel-based"))
full_results<- rbind(full_results, data.frame(accuracy_mat_array[-(which(accuracy_mat_array$treecov == "NTM")), c(1,2,4)], 
                                              Type = "Mature Parcel-based"))

ggplot(full_results, aes(x = landcov, y = treecov, fill = accuracy)) +
  geom_tile(color = "white", linewidth = 0.5) +
  facet_wrap(~Type, nrow =2, ncol = 2)+
  geom_text(aes(label = sprintf("%.2f", accuracy)), color = "black", size = 3) +
  scale_fill_viridis_c(limits = c(0,1), option = "plasma") +
  theme_minimal(base_size = 12) +
  labs(
    x = "Land Cover Map",
    y = "Tree Cover Source",
    fill = "Balanced\nAccuracy"
  ) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    panel.grid = element_blank(),
    plot.title = element_text(hjust = 0.5),
    legend.title=element_blank(),
    strip.text.x = element_text(size = 12, face="bold")
  )

ggsave(filename = "C:/Users/am1355/OneDrive - University of Leicester/Publications/Thesis/ch2/figures/accuracy2.jpeg",
       width = 21, height = 21, units = "cm", dpi = 600)




#CLUSTER BOOTSTRAP AS ASKE BY REVIEWERS
##produces heatmaps with confidence intervals
set.seed(121)

#placing nas

bootstrap_BA <- function(data, landcov, treecov, n = 1000) {
  
  farms <- unique(data$Name)
  
  results <- replicate(n, {
    
    sampled <- sample(farms, 25, replace = TRUE)
    
    tmp <- do.call(rbind, lapply(sampled, function(x)
      data[data$Name == x, ]))
    
    pred <- rep("C", nrow(tmp))
    
    pred[which(tmp[[landcov]] %in% c("Pasture", "Arable") &
                 tmp[[treecov]] >= 5)] <- "AF"
    
    if (!all(c("AF", "C") %in% tmp$Type_simp)) {
      NA_real_
    } else {
      weighted_balanced_accuracy(tmp$Type_simp, pred, tmp$overlap_a)
    }
  })
  
  quantile(results, c(0.025, 0.975), na.rm = TRUE)
}
bootstrap_BA(parcel_results2, "UKCEH", "CHM")

#getting this all into a singular table
CI_results <- expand.grid(
  landcov = c("UKCEH", "CORINE", "ODSE", "OSMLU"),
  treecov = c("TCD10m", "TCD100m", "ETH", "CHM",
              "PS", "SWF", "TOW", "DF", "DF_trained"),
  stringsAsFactors = FALSE
)

CI_results$lower <- NA_real_
CI_results$upper <- NA_real_

set.seed(121)
for (i in seq_len(nrow(CI_results))) {
  d <- parcel_results2
  if (CI_results$treecov[i] == "TOW")
    d <- d[d$Country == "England", ]
  ci <- bootstrap_BA(
    d,
    CI_results$landcov[i],
    CI_results$treecov[i]
  )
  CI_results$lower[i] <- ci[1]
  CI_results$upper[i] <- ci[2]
}

#View(CI_results)

library(tidyr)
library(dplyr)
#making CI_results into a wide table
CI_table <- CI_results %>%
  mutate(CI = sprintf("%.2f - %.2f", lower, upper)) %>%
  select(treecov, landcov, CI) %>%
  pivot_wider(names_from = landcov, values_from = CI, names_sort = TRUE) %>%
  mutate(treecov = factor(treecov,
                          levels = c("TOW", "TCD10m", "TCD100m", "SWF", "PS",
                                     "CHM", "ETH", "DF_trained", "DF"))) %>%
  arrange(treecov)

View(CI_table)

#mature CI rresults
CI_results_mature <- expand.grid(
  landcov = c("UKCEH", "CORINE", "ODSE", "OSMLU"),
  treecov = c("TCD10m", "TCD100m", "ETH", "CHM",
              "PS", "SWF", "TOW", "DF", "DF_trained"),
  stringsAsFactors = FALSE
)

CI_results_mature$lower <- NA_real_
CI_results_mature$upper <- NA_real_
for (i in seq_len(nrow(CI_results_mature))) {
  d <- parcel_results2[-which(parcel_results2$Planted > 2005),]
  if (CI_results_mature$treecov[i] == "TOW")
    d <- d[d$Country == "England", ]
  ci <- bootstrap_BA(
    d,
    CI_results_mature$landcov[i],
    CI_results_mature$treecov[i]
  )
  CI_results_mature$lower[i] <- ci[1]
  CI_results_mature$upper[i] <- ci[2]
}
#to table
CI_table_mature <- CI_results_mature %>%
  mutate(CI = sprintf("%.2f - %.2f", lower, upper)) %>%
  select(treecov, landcov, CI) %>%
  pivot_wider(names_from = landcov, values_from = CI, names_sort = TRUE) %>%
  mutate(treecov = factor(treecov,
                          levels = c("TOW", "TCD10m", "TCD100m", "SWF", "PS",
                                     "CHM", "ETH", "DF_trained", "DF"))) %>%
  arrange(treecov)

#pixel bootstrap
bootstrap_pixel_BA <- function(data, landcov, treecov, n = 1000) {
  
  thresholds <- c(TCD10m = 5, TCD100m = 5, ETH = 10,
                  CHM = 3, PS = 10, SWF = 1,
                  TOW = 1, DF = 1, DF_trained = 1)
  
  pred <- rep("C", nrow(data))
  pred[which(data[[landcov]] %in% c("Pasture", "Arable") &
               data[[treecov]] >= thresholds[treecov])] <- "AF"
  
  true <- data$Type2
  
  # Calculate confusion matrix counts for each farm
  counts <- aggregate(
    cbind(TP = as.integer(pred == "AF" & true == "AF"),
          TN = as.integer(pred == "C" & true == "C"),
          FP = as.integer(pred == "AF" & true == "C"),
          FN = as.integer(pred == "C" & true == "AF")),
    by = list(Name = data$Name), FUN = sum
  )
  
  # Bootstrap farm-level counts
  results <- replicate(n, {
    
    sampled <- sample(nrow(counts), 25, replace = TRUE)
    x <- colSums(counts[sampled, -1, drop = FALSE])
    
    if ((x["TP"] + x["FN"]) == 0 ||
        (x["TN"] + x["FP"]) == 0) {
      NA_real_
    } else {
      ((x["TP"] / (x["TP"] + x["FN"])) +
         (x["TN"] / (x["TN"] + x["FP"]))) / 2
    }
  })
  
  quantile(results, c(0.025, 0.975), na.rm = TRUE)
}

bootstrap_pixel_BA(d, "CORINE", "TOW")

#getting for all
CI_pixel <- expand.grid(
  landcov = c("UKCEH", "CORINE", "ODSE", "OSMLU"),
  treecov = c("TCD10m", "TCD100m", "ETH", "CHM",
              "PS", "SWF", "TOW", "DF", "DF_trained"),
  stringsAsFactors = FALSE
)

CI_pixel$lower <- NA_real_
CI_pixel$upper <- NA_real_
for (i in 1:nrow(CI_pixel)) {
  d <- pixel_results2
  if (CI_pixel$treecov[i] == "TOW")
    d <- d[d$COuntry == "England", ]
  
  ci <- bootstrap_pixel_BA(
    d, CI_pixel$landcov[i], CI_pixel$treecov[i]
  )
  CI_pixel$lower[i] <- ci[1]
  CI_pixel$upper[i] <- ci[2]
}

CI_table_pixel <- CI_pixel %>%
  mutate(CI = sprintf("%.2f - %.2f", lower, upper)) %>%
  select(treecov, landcov, CI) %>%
  pivot_wider(names_from = landcov, values_from = CI, names_sort = TRUE) %>%
  mutate(treecov = factor(treecov,
                          levels = c("TOW", "TCD10m", "TCD100m", "SWF", "PS",
                                     "CHM", "ETH", "DF_trained", "DF"))) %>%
  arrange(treecov)

#mature pixel
CI_pixel_mature <- expand.grid(
  landcov = c("UKCEH", "CORINE", "ODSE", "OSMLU"),
  treecov = c("TCD10m", "TCD100m", "ETH", "CHM",
              "PS", "SWF", "TOW", "DF", "DF_trained"),
  stringsAsFactors = FALSE
)

CI_pixel_mature$lower <- NA_real_
CI_pixel_mature$upper <- NA_real_
for (i in 1:nrow(CI_pixel_mature)) {
  d <- pixel_results2[-which(pixel_results2$Planted > 2005),]
  if (CI_pixel_mature$treecov[i] == "TOW")
    d <- d[d$COuntry == "England", ]
  
  ci <- bootstrap_pixel_BA(
    d, CI_pixel_mature$landcov[i], CI_pixel_mature$treecov[i]
  )
  CI_pixel_mature$lower[i] <- ci[1]
  CI_pixel_mature$upper[i] <- ci[2]
}

CI_table_pixel_mature <- CI_pixel_mature %>%
  mutate(CI = sprintf("%.2f - %.2f", lower, upper)) %>%
  select(treecov, landcov, CI) %>%
  pivot_wider(names_from = landcov, values_from = CI, names_sort = TRUE) %>%
  mutate(treecov = factor(treecov,
                          levels = c("TOW", "TCD10m", "TCD100m", "SWF", "PS",
                                     "CHM", "ETH", "DF_trained", "DF"))) %>%
  arrange(treecov)


#running GLMM
#now i want to test the effect of pixel vs parcel based, tree planting age, etc on accuracy of results
#function to make the results similar
make_model_data <- function(data, method) {
  
  results <- list()
  
  for (l in landcovs) {
    for (t in treecovs) {
      
      d <- data
      
      if (t == "TOW")
        d <- d[d$Country == "England", ]
      
      if (method == "Parcel") {
        threshold <- 5
      } else {
        threshold <- thresholds[match(t, treecovs)]
      }
      
      pred <- rep("C", nrow(d))
      
      pred[which(d[[l]] %in% c("Arable", "Pasture") &
                   d[[t]] >= threshold)] <- "AF"
      
      true <- ifelse(d$Type %in% c("SA", "SP"), "AF", "C")
      
      d$correct <- as.numeric(pred == true)
      
      if (method == "Parcel") {
        d$weight <- d$overlap_a
      } else {
        d$weight <- 1
      }
      
      results[[paste(l, t)]] <- d %>%
        group_by(Name, Type, Planted, Country) %>%
        summarise(
          correct_n = sum(correct * weight),
          incorrect_n = sum((1 - correct) * weight),
          .groups = "drop"
        ) %>%
        mutate(
          landcov = l,
          treecov = t,
          Method = method
        )
    }
  }
  
  bind_rows(results)
}
pixel_results_new <- pixel_results2
names(pixel_results_new)[17] <- "Country" #changing name

parcel_model <- make_model_data(parcel_results2, "Parcel")

pixel_model <- make_model_data(pixel_results_new, "Pixel")

model_data <- bind_rows(parcel_model, pixel_model)

#trying to fit a model
library(dplyr)
library(glmmTMB)

model_age <- model_data %>%
  filter(Type %in% c("SA", "SP")) %>%
  mutate(
    Planted = as.numeric(Planted),
    Age = 2020 - Planted,
    Accuracy = correct_n / (correct_n + incorrect_n),
    Accuracy_beta = pmin(pmax(Accuracy, 0.001), 0.999)
  ) %>%
  filter(!is.na(Accuracy_beta))

model_age$Accuracy_beta <- pmin(
  pmax(model_age$Accuracy, 0.001), 0.999
)

library(glmmTMB)

model_age_Accuracy_beta <- glmmTMB(
  Accuracy_beta ~ Age + landcov + treecov + Method + (1 | Name),
  family = beta_family(link = "logit"),
  data = model_age
)

summary(model_age_Accuracy_beta)
drop1(model_age_Accuracy_beta, test = "Chisq")


#calculation of uncertainitys for user and producer accuracy 
#loading the raster
AF_map <- rast("C:/Users/am1355/OneDrive - University of Leicester/Publications/Thesis/ch2/data/full_map.vrt")

AF_results <- data.frame(Name = NA, Planted = NA, Country = NA,
                         Type = NA, AF = NA)
for(i in 1:length(studysites)){
  tmp <- data.frame(Name = studysites$Name[i], Planted = studysites$Planted[i], 
                    Country = studysites$Country[i], Type = studysites$Type[i],
                    AF = terra::extract(AF_map, studysites[i,],
                                     ID = FALSE))
  #remaming
  names(tmp) <- names(AF_results)
  #binding
  AF_results <- rbind(AF_results, tmp)
}
AF_results$pred_4 <- "C"
AF_results$pred_4[which(AF_results$AF >= 4)] <- "AF"
AF_results$pred_3 <- "C"
AF_results$pred_3[which(AF_results$AF >= 3)] <- "AF"
AF_results$True <- "C"
AF_results$True[which(AF_results$Type %in% c("SA", "SP"))] <- "AF"

#function for accuracies
accuracy <- function(true, pred) {
  TP <- sum(true == "AF" & pred == "AF")
  FP <- sum(true == "C"  & pred == "AF")
  FN <- sum(true == "AF" & pred == "C")
  c(User = if (TP + FP > 0) TP / (TP + FP) else NA_real_, Producer = if (TP + FN > 0) TP / (TP + FN) else NA_real_)
}
#getting this for mature data
accuracy(AF_results$True[which(AF_results$Planted<2005)], AF_results$pred_3[which(AF_results$Planted<2005)])
accuracy(AF_results$True[which(AF_results$Planted<2005)], AF_results$pred_4[which(AF_results$Planted<2005)])

set.seed(111)

farms <- split(AF_results[which(AF_results$Planted<2005),], AF_results$Name[which(AF_results$Planted<2005)])
#farms <- split(AF_results, AF_results$Name)


#for quality flag of 3 and above
boot <- replicate(1000, {
  sampled <- sample(seq_along(farms), length(farms), replace = TRUE)
  
  x <- do.call(rbind, farms[sampled])
  
  accuracy(x$True, x$pred_3)
})
CI <- t(apply(boot, 1, quantile,
              probs = c(0.025, 0.975),
              na.rm = TRUE))

print(CI)
#and now for 4 and above
boot4 <- replicate(1000, {
  sampled <- sample(seq_along(farms), length(farms), replace = TRUE)
  
  x <- do.call(rbind, farms[sampled])
  
  accuracy(x$True, x$pred_4)
})
CI4 <- t(apply(boot4, 1, quantile,
              probs = c(0.025, 0.975),
              na.rm = TRUE))
print(CI4)

