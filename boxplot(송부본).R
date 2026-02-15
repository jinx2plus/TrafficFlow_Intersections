rm(list=ls()) # erase all
install.packages("dplyr")
install.packages("pacman")
library(pacman)
install.packages("ggplot2")
library(ggplot2)
install.packages('bit64')
install.packages("data.table")
install.packages("lubridate")
library("data.table")
library(bit64)
library(scales)
library(lubridate)
library(tidyverse)
library(stats)
install.packages("DataCombine")
library(dplyr)
p_load("DataCombine","data.table","lubridate","dplyr","beepr","bit64","lubridate")

#RSE ??ê°?(??€?ƒì§€3)ë¡? ? ?š©?•œ ?ŒŒ?¼(?–‘ë°©í–¥ ê³ ë ¤?•˜ë©? 50ê°?)
#setwd("C:/Users/YJP/Documents/2019 ë°•ìš©ì§?/1. ?ë£Œë¶„?„/2. data #9")
#setwd("C:/Users/pc/Documents/?‹ ?˜¸ê³¼ì œ")
setwd("C:/Users/User/Documents/KOTI/20191206 µ¥ÀÌÅÍ ºĞ¼®/12¿ù µ¥Ÿæ")
RSE_SECTN_TABLE <-read.csv('RSE_ANAAREA_D3_v6.csv')
main_rse <- read.csv('main_rse.csv') 
#ë¶„ë‹¨?œ„ ?„ì¶? ê´€? ¨ ê³„ì‚° (15ë¶?:96, 5ë¶?:288)
x <- 96

for (m in 1:length(main_rse)) {
#ë³? ë¶„ì„
  # 20191203
  naljja <- 20191203
  form = sprintf('ORT_RSE_COLCT_INFO_%s.csv', naljja)
  data <- read.csv(file=form)
  data2 <- subset(data,select = c(OBE_ID,BEFORE_RSE_ID,RSE_ID,BEFORE_COLCT_YMDHMS,NOW_COLCT_YMDHMS,BEFORE_NOW_TRVL_TM, BEFORE_NOW_PROCESS_ERROR_CD,REG_DT)) #?•„?š”?•œ ê²ƒë§Œ ? •? ¬
  data2 <- unique(data2) #ì¤‘ë³µ?˜?Š” row ? œê±? 
  data2_erase <- data2[which(data2$BEFORE_NOW_PROCESS_ERROR_CD=='1305'),] #?—?Ÿ¬ ?–‰ ? œê±?(1303 ? œê±?, 1305 ?„ ?ƒ)
  data2_erase$"RSE_SECTN" <- NA 
  data2_erase$"RSE_SECTN" <- paste(data2_erase$BEFORE_RSE_ID,data2_erase$RSE_ID,sep='') #?‘?—´ ?•©ì¹˜ê¸° 
  data3 <- filter(data2_erase, RSE_ID == "RSE8069"| RSE_ID == "RSE7068"|RSE_ID =="RSE7058" |RSE_ID =="RSE7059" | RSE_ID =="RSE7109" | RSE_ID =="RSE7120" | RSE_ID =="RSE7097" | RSE_ID =="RSE7121" | RSE_ID =="RSE7124" | RSE_ID =="RSE7125"|RSE_ID == "RSE7194")
  #data3 <- data2_erase
  data4 <- filter(data2_erase,BEFORE_RSE_ID == "RSE8069"| BEFORE_RSE_ID == "RSE7068"| BEFORE_RSE_ID =="RSE7058"| BEFORE_RSE_ID =="RSE7059"| BEFORE_RSE_ID =="RSE7109"| BEFORE_RSE_ID =="RSE7120"| BEFORE_RSE_ID =="RSE7097"| BEFORE_RSE_ID =="RSE7121"| BEFORE_RSE_ID =="RSE7124"| BEFORE_RSE_ID =="RSE7125"| BEFORE_RSE_ID =="RSE7194")
  #data4 <- data2_erase
  chosendata <- list(data3,data4) #2ê°œì˜ ?°?´?„°?”„? ˆ?„?„ ?•©ì¹œë‹¤ 
  data5 <- do.call("rbind", chosendata)
  data5 <- unique(data5)
  ###
  data6 <- merge.data.frame(RSE_SECTN_TABLE,data5,by=c("RSE_SECTN")) #RSEê±°ë¦¬ê°€ ëª…ì‹œ?œ ?ŒŒ?¼ê³? ?•©ì¹˜ê¸°(?Š¹ì§?: RSEê±°ë¦¬ê°€ ëª…ì‹œ?˜ì§€ ?•Š??€ Row?Š” ?‚­? œ?¨) (ëª©ì : ë§í¬ë³? ê±°ë¦¬ ?–‰?„ ì¶”ê?€?•˜ê¸? ?œ„?•¨) 
  
  #?‚ ì§? ë°? ?‹œê°? ë³€?™˜ 
  #data6$NOW_COLCT_YMDHMS2 <- as.POSIXct(data6$NOW_COLCT_YMDHMS, format='%Y%m%d%H%M%S', origin= "1970-01-01", tz="UTC")
  #data6$BEFORE_COLCT_YMDHMS2 <- as.POSIXct(data6$BEFORE_COLCT_YMDHMS, format='%Y%m%d%H%M%S', origin= "1970-01-01", tz="UTC")
  data6$NOW_COLCT_YMDHMS2 <- parse_date_time(data6$NOW_COLCT_YMDHMS, orders = "Ymd HMS")
  data6$BEFORE_COLCT_YMDHMS2 <- parse_date_time(data6$BEFORE_COLCT_YMDHMS, orders = "Ymd HMS") 
  data6$"time2" <- NA  
  data6$"time2" <- data6$NOW_COLCT_YMDHMS2 - data6$BEFORE_COLCT_YMDHMS2 #RSEê°? ?‹œê°? ì¶”ê?€(ì´?)
  data6$"date" <- NA
  data6$"date" <- as.Date(data6$NOW_COLCT_YMDHMS2) 
  data6$"time" <- NA
  data6$"time" <- format(as.POSIXct(data6$NOW_COLCT_YMDHMS2) ,format = "%H:%M:%S")
  data6$"timegroup" <- NA
  data6 <- rbind(data6[which(!data6$time2 >= 300),],data6[is.na(data6$time2),])
  data6 <- filter(data6,BEFORE_NOW_TRVL_TM<=500)
  
  #RSE_SECTN_TABLE ì¤? data6?— ?—†?Š” RSEë§í¬?Š” ? œê±? ?•˜ê¸? #merge.data.frame(RSE_R,time_interval,by=c("tg"))
  RSE_CHOSEN <- as.data.frame(table(data6$RSE_SECTN)) # data6?˜ ?ˆ?Š” RSESECTION ë§? ê³ ë¥´ê¸? 
  colnames(RSE_CHOSEN)[1] <- "RSE_SECTN" #(?—´ ?´ë¦? ë°”ê¾¸ê¸?)##??
  RSE_SECTN_TABLE2 <- merge.data.frame(RSE_CHOSEN,RSE_SECTN_TABLE,by=c("RSE_SECTN")) #ê±°ë¦¬?‘œê¸°ëœ ?‘œ(RSE_SECTN_TABLE)??€ ì¡´ì¬?•˜?Š” RSESECTION?„ ?•©ì¹˜ê¸°(by column)
  # RSE SECTN?˜ FREQê°€ 0?´ ?•„?‹Œ ê²½ìš°ë§? ê±¸ëŸ¬?‚´ê¸? 
  main_rse1 <- NA
  main_rse1 <- data.frame(main_rse1)
  for (j in 1:nrow(RSE_SECTN_TABLE2)) {
    if (RSE_SECTN_TABLE2$Freq[j]>"0") { main_rse1[j,1] <- RSE_SECTN_TABLE2$RSE_SECTN[j]
    }
  }
  
  #??€?•ˆ1
  RSE_SECTN_TABLE3 <- RSE_SECTN_TABLE2[which(!RSE_SECTN_TABLE2$Freq=='0'),]
  RSE_SECTN_TABLE4 <- RSE_SECTN_TABLE3[c(order(RSE_SECTN_TABLE3$No)),]
  rownames(RSE_SECTN_TABLE4) <-  seq(length=nrow(RSE_SECTN_TABLE4))
  main_rse <- factor(RSE_SECTN_TABLE3$RSE_SECTN)
  rownames(RSE_SECTN_TABLE3) <-  seq(length=nrow(RSE_SECTN_TABLE3))
  RSE_SECTN_TABLE3 <- RSE_SECTN_TABLE3[order(RSE_SECTN_TABLE3[,3]),]
  
  
  #ì¡°ê±´ ì¶”ê?€ 
  #?†?„ ?—´ ì¶”ê?€
  data6$speed <- NA
  data6$speed <-(data6$dis)/as.double(data6$time2/3600,units='secs')
  data6$speed <- round(data6$speed,2)
  #?°?´?„° ? œê±? ì¡°ê±´ (?†?„ speed ?“±?“±)
  data6 <- filter(data6,speed<=120)
  data6 <- filter(data6,speed>=5)
  data6 <- filter(data6,BEFORE_NOW_TRVL_TM<=500)
  data6_1 <- data6
  
  #(data6)RSEë§í¬ë¥? ?‚ ì§œë³„ë¡? ??€?¥
  resultRSELINK <-  as.data.frame(table(data6$RSE_SECTN))
  resultRSELINK$date <- NA
  resultRSELINK$date <- naljja #3?—´?— ?‚ ì§? ì¶”ê?€(?‘œê¸?)
  resultRSELINK <-  as.data.frame(resultRSELINK)
  form =sprintf('RSE_SECTION_%s.csv',naljja)
  fwrite(resultRSELINK, file=form)
  
  
  #?‹¤ë¥? ?‚ ì§? ?°?´?„° ë¶„ì„
  naljja <- 20191204
  form = sprintf('ORT_RSE_COLCT_INFO_%s.csv', naljja)
  data <- read.csv(file=form)
  data2 <- subset(data,select = c(OBE_ID,BEFORE_RSE_ID,RSE_ID,BEFORE_COLCT_YMDHMS,NOW_COLCT_YMDHMS,BEFORE_NOW_TRVL_TM, BEFORE_NOW_PROCESS_ERROR_CD,REG_DT)) #?•„?š”?•œ ê²ƒë§Œ ? •? ¬
  data2 <- unique(data2) #ì¤‘ë³µ?˜?Š” row ? œê±? 
  data2_erase <- data2[which(data2$BEFORE_NOW_PROCESS_ERROR_CD=='1305'),] #?—?Ÿ¬ ?–‰ ? œê±?(1303 ? œê±?, 1305 ?„ ?ƒ)
  data2_erase$"RSE_SECTN" <- NA 
  data2_erase$"RSE_SECTN" <- paste(data2_erase$BEFORE_RSE_ID,data2_erase$RSE_ID,sep='') #?‘?—´ ?•©ì¹˜ê¸° 
  data3 <- filter(data2_erase, RSE_ID == "RSE8069"| RSE_ID == "RSE7068"|RSE_ID =="RSE7058" |RSE_ID =="RSE7059" | RSE_ID =="RSE7109" | RSE_ID =="RSE7120" | RSE_ID =="RSE7097" | RSE_ID =="RSE7121" | RSE_ID =="RSE7124" | RSE_ID =="RSE7125"|RSE_ID == "RSE7194")
  #data3 <- data2_erase
  data4 <- filter(data2_erase,BEFORE_RSE_ID == "RSE8069"| BEFORE_RSE_ID == "RSE7068"| BEFORE_RSE_ID =="RSE7058"| BEFORE_RSE_ID =="RSE7059"| BEFORE_RSE_ID =="RSE7109"| BEFORE_RSE_ID =="RSE7120"| BEFORE_RSE_ID =="RSE7097"| BEFORE_RSE_ID =="RSE7121"| BEFORE_RSE_ID =="RSE7124"| BEFORE_RSE_ID =="RSE7125"| BEFORE_RSE_ID =="RSE7194")
  #data4 <- data2_erase
  chosendata <- list(data3,data4) #2ê°œì˜ ?°?´?„°?”„? ˆ?„?„ ?•©ì¹œë‹¤ 
  data5 <- do.call("rbind", chosendata)
  data5 <- unique(data5)
  ###
  data6 <- merge.data.frame(RSE_SECTN_TABLE,data5,by=c("RSE_SECTN")) #RSEê±°ë¦¬ê°€ ëª…ì‹œ?œ ?ŒŒ?¼ê³? ?•©ì¹˜ê¸°(?Š¹ì§?: RSEê±°ë¦¬ê°€ ëª…ì‹œ?˜ì§€ ?•Š??€ Row?Š” ?‚­? œ?¨) (ëª©ì : ë§í¬ë³? ê±°ë¦¬ ?–‰?„ ì¶”ê?€?•˜ê¸? ?œ„?•¨) 
  
  #?‚ ì§? ë°? ?‹œê°? ë³€?™˜ 
  #data6$NOW_COLCT_YMDHMS2 <- as.POSIXct(data6$NOW_COLCT_YMDHMS, format='%Y%m%d%H%M%S', origin= "1970-01-01", tz="UTC")
  #data6$BEFORE_COLCT_YMDHMS2 <- as.POSIXct(data6$BEFORE_COLCT_YMDHMS, format='%Y%m%d%H%M%S', origin= "1970-01-01", tz="UTC")
  data6$NOW_COLCT_YMDHMS2 <- parse_date_time(data6$NOW_COLCT_YMDHMS, orders = "Ymd HMS")
  data6$BEFORE_COLCT_YMDHMS2 <- parse_date_time(data6$BEFORE_COLCT_YMDHMS, orders = "Ymd HMS") 
  data6$"time2" <- NA  
  data6$"time2" <- data6$NOW_COLCT_YMDHMS2 - data6$BEFORE_COLCT_YMDHMS2 #RSEê°? ?‹œê°? ì¶”ê?€(ì´?)
  data6$"date" <- NA
  data6$"date" <- as.Date(data6$NOW_COLCT_YMDHMS2) 
  data6$"time" <- NA
  data6$"time" <- format(as.POSIXct(data6$NOW_COLCT_YMDHMS2) ,format = "%H:%M:%S")
  data6$"timegroup" <- NA
  data6 <- rbind(data6[which(!data6$time2 >= 300),],data6[is.na(data6$time2),])
  data6 <- filter(data6,BEFORE_NOW_TRVL_TM<=500)
  
  #ì¡°ê±´ ì¶”ê?€ 
  #?†?„ ?—´ ì¶”ê?€
  data6$speed <- NA
  data6$speed <-(data6$dis)/as.double(data6$time2/3600,units='secs')
  data6$speed <- round(data6$speed,2)
  #?°?´?„° ? œê±? ì¡°ê±´ (?†?„ speed ?“±?“±)
  data6 <- filter(data6,speed<=120)
  data6 <- filter(data6,speed>=5)
  data6 <- filter(data6,BEFORE_NOW_TRVL_TM<=500)
  data6_2 <- data6

  #(data6)RSEë§í¬ë¥? ?‚ ì§œë³„ë¡? ??€?¥
  resultRSELINK <-  as.data.frame(table(data6$RSE_SECTN))
  resultRSELINK$date <- NA
  resultRSELINK$date <- naljja #3?—´?— ?‚ ì§? ì¶”ê?€(?‘œê¸?)
  resultRSELINK <-  as.data.frame(resultRSELINK)
  form =sprintf('RSE_SECTION_%s.csv',naljja)
  fwrite(resultRSELINK, file=form)
  
  # Graph  ê·¸ë¦¬ê¸?(ë§í¬ë³? ?‚ ì§œë³„ ê·¸ë˜?”„) 
   main_rse_temp <- main_rse[m]
    #RSE_R??€ ?•„?„°?•œ ? „ì²?  data ì¤? ë¶„ì„ RSE?— ?•´?‹¹?•˜?Š” ê²ƒë§Œ ê³ ë¥´ê¸? 
    RSE_R_1 <- filter(data6_1,RSE_SECTN %in% main_rse_temp)
    #15ë¶? ?—´ ì¶”ê?€ 
    RSE_R_1$time_interval <- NA
   # RSE_R_1 <- merge.data.frame(RSE_R_1,time_interval,by=c("tg"))
    RSE_R_1$speed <- NA
    RSE_R_1$speed <- (RSE_R_1$dis)/as.double(RSE_R_1$time2/3600,units='secs') #km/h, dis?Š” km ?‹¨?œ„?‹ˆê¹? ë³„ë„ ê³„ì‚° ë¶ˆí•„?š”, ?›?˜   ì´ˆë‹¨?œ„ë¥? ?‹œê°„ë‹¨?œ„ë¡? ë§ì¶°ì¤?, time2?Š” ì´ˆë‹¨?œ„ 
    # Graph  ê·¸ë¦¬ê¸?(ë§í¬ë³? ?‚ ì§œë³„ ê·¸ë˜?”„) 
    main_rse_temp <- main_rse[m]
    #RSE_R??€ ?•„?„°?•œ ? „ì²?  data ì¤? ë¶„ì„ RSE?— ?•´?‹¹?•˜?Š” ê²ƒë§Œ ê³ ë¥´ê¸? 
    RSE_R_2 <- filter(data6_2,RSE_SECTN %in% main_rse_temp)
    #15ë¶? ?—´ ì¶”ê?€ 
    RSE_R_2$time_interval <- NA
   # RSE_R_2 <- merge.data.frame(RSE_R_2,time_interval,by=c("tg"))
    RSE_R_2$speed <- NA
    RSE_R_2$speed <- (RSE_R_2$dis)/as.double(RSE_R_2$time2/3600,units='secs') #km/h, dis?Š” km ?‹¨?œ„?‹ˆê¹? ë³„ë„ ê³„ì‚° ë¶ˆí•„?š”, ?›?˜   ì´ˆë‹¨?œ„ë¥? ?‹œê°„ë‹¨?œ„ë¡? ë§ì¶°ì¤?, time2?Š” ì´ˆë‹¨?œ„ 
    
    #?ˆ?Š¤?† ê·¸ë¨ ê·¸ë¦¬ê¸?
    #c <- hist(RSE_R$speed, main=main_rse[m], xlab="km/h", col="#80fd3d", breaks=seq(0, 100, 5))
    speed_all <- NA
    group_a <- data.frame(group = "20191203", value = RSE_R_1$speed)
    group_b <- data.frame(group = "20191204", value = RSE_R_2$speed)
    speed_all <- rbind(group_a,group_b) #?‘?—´ ?•©ì¹˜ê¸°
    
    
    #ë³„ë„ ?°?´?„°?”„? ˆ?„?œ¼ë¡? 
    for (n in 1:nrow(resultRSELINK)) {
      if group_a$main_rse_temp=
    }
    
    
    a<-ggplot(speed_all, aes(x=group, y=value)) + geom_boxplot() + stat_summary(fun.y="mean", geom="point", shape=22, size=2, fill="blue") + xlab("Day") + ylab("Speed(km/h)") + scale_y_continuous(limits = c(0, 80)) + stat_summary(geom = "text", fun.y = "mean", position = position_nudge(x = 0.15), aes(label=sprintf("%.0f", ..y..)), size = 3) + stat_summary(geom = "text", fun.y = quantile, position = position_nudge(x = 0.48),aes(label=sprintf("%.0f", ..y..)), size = 3)  + ggtitle(main_rse_temp) + theme(plot.title = element_text(hjust = 0.5)) 
    a+theme(plot.title = element_text(color="black", size=8))
    ggsave(a, file=paste("boxplot", main_rse_temp ,".jpeg", sep="")) 
    
#    ggplot(data=RSE_R, aes(x = speed), xlab="km/h", col="#80fd3d") + geom_histogram(binwidth=5, fill="green", colour="black") + ggtitle(main_rse_temp) +
#      theme(plot.title = element_text(hjust = 0.5)) + xlab("Speed(km/h)") + ylab("Count") + scale_x_continuous(limits = c(0, 100))
#    ggsave(file=paste(main_rse_temp,"_",naljja,"_histogram2",".jpeg", sep="")) 

    
}


