#  LAM - 2/1/2016-  script to create tables and graphs for the OWQI results
#  Change line 103 to current water year and run entire page 

# set working directory 
setwd("//deqlab1/WQM/OWQI/R/Final")
require(dplyr)
require(ggplot2)
require(reshape2)
require(reshape)
library(tidyr)

# create one file for all 10yr min seasonal averages end year 90 to present 
files <- list.files("10yr", full.names=TRUE)
dl <- length(files)
MSA <- data.frame()
for (i in 1:dl) {
        MSA <- rbind(MSA, read.csv(files[i]))
        }        

        
# create one file for all Trend files end year 90 to present 
T_files <- list.files("Trend", full.names=TRUE)
Tl <- length(T_files)
Trend <- data.frame()
for (i in 1:Tl) {
        Trend <- rbind(Trend, read.csv(T_files[i]))
} 


#### Filter min seasonal averages for KPM reporting #####
Cond_OWQI <- MSA[, c('Station','Water_year','End_YR','owqi_10yr_min', 'owqi_10yr_cond')]
WYrs <- unique(Cond_OWQI$Water_year)
Cond_E.G <- filter(Cond_OWQI, owqi_10yr_cond == "Excellent" | owqi_10yr_cond == "Good")
cond_yrs <- group_by(Cond_OWQI, End_YR)
cond_n <- reframe(cond_yrs, length(Station))
cond_n <- cbind(cond_n, WYrs)
colnames(cond_n) <- c("End_YR", "N.Stations.Cond", "Water.Years")
cond_yrs.EG <- group_by(Cond_E.G, End_YR)
cond_n.EG <- reframe(cond_yrs.EG, length(Station))
colnames(cond_n.EG) <- c("End_YR", "N.Stations.EG")
kpm.cond <- merge(cond_n,cond_n.EG, all=T) %>%
            mutate(P.E.G = (N.Stations.EG/N.Stations.Cond)*100) 
            
#### Trend KPMs######
# filter for only OWQI and sample size greater than 30 
Trend_OWQI <- filter(Trend, Parameter == "owqi", N >= 30)

# Trends by year 
yrs <- group_by(Trend_OWQI, End_YR)
n <- reframe(yrs, length(Station))
colnames(n) <- c("End_YR", "N.Stations.Trend")

kpm.inc <- yrs %>%  ######Dan removed the pound sign before lines 54 and 60, should lines 55 and 61 be commented out? The values produced are very slightly different######
        filter(Signif.80. == "YES+") %>%
        filter(Trend == "INC") %>%
        reframe(length(Trend)) 
colnames(kpm.inc) <- c("End_YR", "N.IMP")

kpm.dec <- yrs %>% 
        filter(Signif.80. == "YES-") %>%
        filter(Trend == "DEC") %>%
        reframe(length(Trend)) 
colnames(kpm.dec) <- c("End_YR", "N.DEC")
        
kpm.trend <- merge(merge(n, kpm.inc, all=T), kpm.dec, all=T) %>%
                mutate(P.INC = (N.IMP/N.Stations.Trend)*100) %>%
                mutate(P.DEC = (N.DEC/N.Stations.Trend)*100)

## make a table with all KPMs
kpm.all <-merge(kpm.cond, kpm.trend, all=T) 
kpm.all <- kpm.all[, c("End_YR","Water.Years","N.Stations.Cond","P.E.G","N.Stations.Trend","P.INC","P.DEC")]
write.csv(kpm.all, "kpm.csv", row.names = FALSE)

# Generate KPM graph
kpm.t.long <- melt(kpm.all, id.vars = c("End_YR","Water.Years","N.Stations.Cond","P.E.G","N.Stations.Trend"))


############ KPM GRAPH ##################
k <- ggplot(kpm.t.long) +
        geom_bar(aes(Water.Years, value, fill=variable),stat="identity", position=position_dodge()) +
        geom_line(aes(x= as.numeric(Water.Years), y= P.E.G, colour = "", group = 1), size = 1) + 
        geom_point(aes(x= as.numeric(Water.Years), y= P.E.G, colour = "", group = 1),  size = 4) 
k <- k + scale_fill_manual(values=c("deepskyblue2", "firebrick1"),   
        #breaks=c("ctrl", "trt1", "trt2"),
        labels=c("% With Improving Trend in Water Quality", "% With Declining Trend in Water Quality", "% in Excellent and Good Condition"))
k <- k + scale_colour_manual(values = c("darkgreen", "darkgreen"), name = "", labels= c("% with Excellent and Good Status", ""))
k <- k + theme(panel.background = element_blank(), panel.border = element_rect(fill=NA, colour = "grey50", size=NA))
k <- k + ylab('Percent of Sites') + xlab('') + ggtitle('Water Quality Status and Trends in the DEQ Ambient Monitoring Network')
k <- k + theme(axis.text.x = element_text(angle = 90, vjust=0.5))  #hjust = 1
k <- k + theme(axis.ticks.x = element_blank()) 
k <- k + theme(legend.justification=c(1,1), legend.position=c(1,1))
k <- k + theme(legend.title = element_blank()) 
k <- k + theme(legend.key = element_rect(fill = 'white'))
#k <- k + theme(legend.margin = unit(0.5,"cm"))
print(k)
ggsave(plot = k, filename = "KPM.png", width = 11, height = 8.5)


#### OWQI ONLY FINAL TABLE #######
info <- read.csv("Ambient_info.csv") #Check to make sure that info and current have same format for Station ID. Add suffix -ORDEQ to input file if needed. KM 12.2026
OWQI <- merge(Cond_OWQI, Trend_OWQI, all=T)
###############  change the year to current year ############
current <- OWQI[OWQI$End_YR == 2026,]
final_OWQI <- merge(current, info, by = "Station", all = F)
final_OWQI <- final_OWQI[, c("Station","Name_clean","DEC_LAT","DEC_LONG","Amb_Basin",
                             "DEQ_LU","End_YR","Water_year","owqi_10yr_min",
                             "owqi_10yr_cond","Trend","Magnitude")]
write.csv(final_OWQI, "final_OWQI.csv", row.names = FALSE)


#OWQI_all <- merge(current, info, all = F)
OWQI_SL <- OWQI[, c("Station","End_YR","Water_year","owqi_10yr_min",
                             "owqi_10yr_cond","Trend")]
write.csv(OWQI_SL, "OWQI_SL.csv", row.names = FALSE)


##### Subindex condition and trend ######
cond_SI <- MSA[, c("Station","Water_year","End_YR","owqi_10yr_min","owqi_10yr_cond","temp_10yr_min","temp_10yr_cond",
                   "bod_10yr_min", "bod_10yr_cond","ph_10yr_min","ph_10yr_cond","n_10yr_min","n_10yr_cond",
                   "p_10yr_min", "p_10yr_cond","do_10yr_min", "do_10yr_cond","ts_10yr_min","ts_10yr_cond",
                   "bact_10yr_min","bact_10yr_cond")]

# values with n values over 30
Trend_Val <- filter(Trend, N >= 30)
trend_sub <- Trend_Val[, c("Station","Parameter","Years","End_YR","N", "Trend")]
data_wide <- spread(trend_sub, Parameter, Trend)
trend_SI <- data_wide[, c("Station","Years","End_YR","N","bod","bod_si","d_o","do_si", "nh3",
                          "no2","n_si",  "p", "p_si", "temp","temp_si", "ts","ts_si",
                          "bact_si", "ph","ph_si", "owqi")]

results <- merge(cond_SI, trend_SI, all = T)
results <- merge(results, info, all = F)
results <- results[, c("Station","Name_clean", "DEC_LAT","DEC_LONG","Amb_Basin","DEQ_LU","Owner", "Water_year","End_YR",
                       "owqi_10yr_min", "owqi_10yr_cond","owqi","temp_10yr_min","temp_10yr_cond","temp_si", "ph_10yr_min","ph_10yr_cond","ph_si",
                       "do_10yr_min","do_10yr_cond","do_si","bod_10yr_min","bod_10yr_cond","bod_si","ts_10yr_min","ts_10yr_cond",
                        "ts_si","n_10yr_min","n_10yr_cond","n_si", "p_10yr_min","p_10yr_cond","p_si", "bact_10yr_min","bact_10yr_cond",
                        "bact_si")]
write.csv(results, "results_all.csv", row.names = FALSE)
