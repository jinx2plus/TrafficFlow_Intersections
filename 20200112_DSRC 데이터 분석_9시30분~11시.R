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
setwd("C:/Users/User/Documents/KOTI/20191206 µ¥ÀÌÅÍ ºĞ¼®/12¿ù µ¥Ÿæ")

RSE_SECTN_TABLE <-read.csv('RSE_ANAAREA_D3_v6.csv')
mainrse <- read.csv('main_rse.csv') 
#ë¶„ë‹¨?œ„ ?„ì¶? ê´€? ¨ ê³„ì‚° (15ë¶?:96, 5ë¶?:288)
x <- (1440/15) #³¡¿¡ ºĞ´ÜÀ§ 
naljja <- 20191204

#ë³? ë¶„ì„
for (naljja in 20191204) {
  form = sprintf('ORT_RSE_COLCT_INFO_%s.csv', naljja)
  data <- read.csv(file=form)
  data2 <- subset(data,select = c(OBE_ID,BEFORE_RSE_ID,RSE_ID,BEFORE_COLCT_YMDHMS,NOW_COLCT_YMDHMS,BEFORE_NOW_PROCESS_ERROR_CD,REG_DT)) #?•„?š”?•œ ê²ƒë§Œ ? •? ¬
  data2 <- unique(data2) #ì¤‘ë³µ?˜?Š” row ? œê±? 
  data2_erase <- data2[which(data2$BEFORE_NOW_PROCESS_ERROR_CD=='1305'),] #?—?Ÿ¬ ?–‰ ? œê±?(1303 ? œê±?, 1305 ?„ ?ƒ)
  data2_erase$"RSE_SECTN" <- NA 
  data2_erase$"RSE_SECTN" <- paste(data2_erase$BEFORE_RSE_ID,data2_erase$RSE_ID,sep='') #?‘?—´ ?•©ì¹˜ê¸° 
  data3 <- filter(data2_erase, RSE_ID == "RSE8069"| RSE_ID == "RSE7068"|RSE_ID =="RSE7058" |RSE_ID =="RSE7059" | RSE_ID =="RSE7109" | RSE_ID =="RSE7120" | RSE_ID =="RSE7097" | RSE_ID =="RSE7121" | RSE_ID =="RSE7124" | RSE_ID =="RSE7125"|RSE_ID == "RSE7194")
  
  data4 <- filter(data2_erase,BEFORE_RSE_ID == "RSE8069"| BEFORE_RSE_ID == "RSE7068"| BEFORE_RSE_ID =="RSE7058"| BEFORE_RSE_ID =="RSE7059"| BEFORE_RSE_ID =="RSE7109"| BEFORE_RSE_ID =="RSE7120"| BEFORE_RSE_ID =="RSE7097"| BEFORE_RSE_ID =="RSE7121"| BEFORE_RSE_ID =="RSE7124"| BEFORE_RSE_ID =="RSE7125"| BEFORE_RSE_ID =="RSE7194")
  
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
  
  #?‹œê°? ê°„ê²© ?‚˜?ˆ„ê¸?(15ë¶?), xì¶? 64ê°? ê·¸ë£¹(15ë¶? ê°„ê²©)
  time_interval <- format( seq.POSIXt(as.POSIXct(Sys.Date()), as.POSIXct(Sys.Date()+1), by = "15 min"),
                           "%H:%M:%S", tz="GMT")
  time_interval <- as.data.frame.character(time_interval)
  time_interval <- time_interval[-1,]
  row_num <-data.frame(tg = c(1:x))
  time_interval <- cbind(row_num,time_interval)
  
  #?‹œê°„ë?€ë³? ê·¸ë£¹ ?—´ ì¶”ê?€
  for (i in 1:nrow(data6)) {
    tmp <- as.numeric(substr(data6$time[i],4,5))
    if (15>tmp & tmp>=0) { data6$timegroup[i] <- 1
    } else if(30>tmp & tmp >=15){ data6$timegroup[i] <- 2
    } else if(45>tmp & tmp>=30){ data6$timegroup[i] <- 3
    } else {
      data6$timegroup[i] <- 4 
    }
  }
  for (i in 1:nrow(data6)) {
    data6$tg[i] <- 4*as.numeric(substr(data6$time[i],1,2)) + data6$timegroup[i]
  }
  
  #9½Ã30ºĞºÎÅÍ 11½Ã±îÁö ÇÊÅÍ¸µ
  data6 <- filter(data6, tg =="39"|tg =="39"|tg =="40"|tg =="41"|tg =="42"|tg =="43"|tg =="44")
  
  #ì¡°ê±´ ì¶”ê?€ 
  #?†?„ ?—´ ì¶”ê?€
  data6$speed <- NA
  data6$speed <-(data6$dis)/as.double(data6$time2/3600,units='secs')
  data6$speed <- round(data6$speed,2)
  #?°?´?„° ? œê±? ì¡°ê±´ (?†?„ speed ?“±?“±)
  data6 <- filter(data6,speed<=100)
  data6 <- filter(data6,speed>=0)
  
  #?ƒ?œ„ ?•˜?œ„ 10% ? œê±?
  #data6 <- data6 %>% arrange(speed)
  #y <- (nrow(data6)/10)
  #z <- 9*(nrow(data6)/10)
  #data6 <- data6[y:z,]  
  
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
  #RSE_SECTN_TABLE3 <- RSE_SECTN_TABLE2[which(!RSE_SECTN_TABLE2$Freq=='0'),]
  RSE_SECTN_TABLE3 <- RSE_SECTN_TABLE2[c(order(RSE_SECTN_TABLE2$No)),]
  rownames(RSE_SECTN_TABLE3) <-  seq(length=nrow(RSE_SECTN_TABLE3))
  main_rse <- factor(RSE_SECTN_TABLE2$RSE_SECTN)
  rownames(RSE_SECTN_TABLE2) <-  seq(length=nrow(RSE_SECTN_TABLE2))
  RSE_SECTN_TABLE2 <- RSE_SECTN_TABLE2[order(RSE_SECTN_TABLE2[,3]),]
  
  #(data6)RSEë§í¬ë¥? ?‚ ì§œë³„ë¡? ??€?¥
  resultRSELINK <-  as.data.frame(table(data6$RSE_SECTN))
  resultRSELINK$date <- NA
  resultRSELINK$date <- naljja #3?—´?— ?‚ ì§? ì¶”ê?€(?‘œê¸?)
  resultRSELINK <-  as.data.frame(resultRSELINK)
  form =sprintf('RSE_SECTION_%s.csv',naljja)
  fwrite(resultRSELINK, file=form)
  
  #ë°©í–¥ë³? êµì°¨ë¡? 15ë¶„ë³„, RSEë§í¬ë³? êµí†µ?Ÿ‰ êµ¬í•˜ê¸?
  #?„¸?Œ… ì¤? ?•˜?‚˜. #288ê°œì˜ column ì¶”ê?€ 
  cn<- time_interval$time_interval
  for (k in 1:length(cn)){
    RSE_SECTN_TABLE2 [,7+k]<- NA
    colnames(RSE_SECTN_TABLE2)[7+k] <- k
  }
  
  ##
  #ë°©í–¥ë³? êµì°¨ë¡? 15ë¶„ë³„, RSEë§í¬ë³? êµí†µ?Ÿ‰ êµ¬í•˜ê¸?
  #?•´?‹¹ ??€?— ì¡°ê±´?— ë§ëŠ” row?„¸?„œ ?„£ê¸? 
  RSE_SECTN_TABLE_TRAFFIC <- RSE_SECTN_TABLE2
  
  for (a in 1:nrow(RSE_SECTN_TABLE2)) {
    for (b in 1:x) {
      RSE_SECTN_TABLE_TRAFFIC[a,7+b] <- length(which((data6$tg==b) & (data6$No==a)))
    }
  }
  #?—´ ?´ë¦„ì„ 15ë¶? ?‹¨?œ„ë¡? ë°”ê¾¸ê¸?
  for (k in 1:length(cn)){
    colnames(RSE_SECTN_TABLE_TRAFFIC)[k+7] <- as.character(cn[k])
  }
  RSE_SECTION_TABLE_TRAFFIC2 <- cbind(RSE_SECTN_TABLE_TRAFFIC[,c(1:7)],RSE_SECTN_TABLE_TRAFFIC[,c(46:51)])
  #?ŒŒ?¼ ??€?¥(êµí†µ?Ÿ‰ 15ë¶„ë³„ rse linkë³? ê°œìˆ˜)
  form =sprintf('RSE_SECTION_TRAFFIC(15min.RSELINK)_%s.csv',naljja)
  fwrite(RSE_SECTION_TABLE_TRAFFIC2, file=form)
  ##
  # ?‰ê·? ?†?„ê°? êµ¬í•˜ê¸? (15ë¶„ë³„, RSE ë§í¬ë³?)
  RSE_SECTN_TABLE_SPEED <-RSE_SECTN_TABLE2
  
  for (a in 1:nrow(RSE_SECTN_TABLE)) {
    for (b in 1:x) {
      RSE_SECTN_TABLE_SPEED[a,7+b] <- round(mean(data6$speed[data6$tg==b & data6$No==a]),2)
    }
  }
  
  #?—´ ?´ë¦„ì„ 15ë¶? ?‹¨?œ„ë¡? ë°”ê¾¸ê¸?
  for (k in 1:length(cn)){
    colnames(RSE_SECTN_TABLE_SPEED)[7+k] <- as.character(cn[k])
  }
  RSE_SECTION_TABLE_SPEED2 <- cbind(RSE_SECTN_TABLE_SPEED[,c(1:7)],RSE_SECTN_TABLE_SPEED[,c(46:51)])
  
  #?ŒŒ?¼ ??€?¥(?†?„ 15ë¶„ë³„ rse linkë³? ê°œìˆ˜)
  form =sprintf('RSE_SECTION_SPEED(15min.RSELINK)_%s.csv',naljja)
  fwrite(RSE_SECTION_TABLE_SPEED2, file=form)
  
  ##?‰ê·? ?†µ?–‰ ?‹œê°„ê°’ êµ¬í•˜ê¸? 
  RSE_SECTN_TABLE_TRAVELTIME <- RSE_SECTN_TABLE2
  for (a in 1:nrow(RSE_SECTN_TABLE)) {
    for (b in 1:x) {
      RSE_SECTN_TABLE_TRAVELTIME[a,7+b] <- round(mean(data6$time2[data6$tg==b & data6$No==a]),2)
    }
  }
  for (k in 1:length(cn)){
    colnames(RSE_SECTN_TABLE_TRAVELTIME)[7+k] <- as.character(cn[k])
  }
  RSE_SECTION_TABLE_TRAVELTIME2 <- cbind(RSE_SECTN_TABLE_TRAVELTIME[,c(1:7)],RSE_SECTN_TABLE_TRAVELTIME[,c(46:51)]) 
  #?ŒŒ?¼ ??€?¥(?†?„ 15ë¶„ë³„ rse linkë³? ê°œìˆ˜)
  form =sprintf('RSE_SECTION_TRAVELTIME(15min.RSELINK)_%s.csv',naljja)
  fwrite(RSE_SECTION_TABLE_TRAVELTIME2, file=form)
  
  # Graph  ê·¸ë¦¬ê¸?(ë§í¬ë³? ?‚ ì§œë³„ ê·¸ë˜?”„) 
  for (m in 1:length(main_rse)) {
    main_rse_temp <- main_rse[m]
    #RSE_R??€ ?•„?„°?•œ ? „ì²?  data ì¤? ë¶„ì„ RSE?— ?•´?‹¹?•˜?Š” ê²ƒë§Œ ê³ ë¥´ê¸? 
    RSE_R <- filter(data6,RSE_SECTN %in% main_rse_temp)
    #15ë¶? ?—´ ì¶”ê?€ 
    RSE_R$time_interval <- NA
    RSE_R <- merge.data.frame(RSE_R,time_interval,by=c("tg"))
    RSE_R$speed <- NA
    RSE_R$speed <- (RSE_R$dis)/as.double(RSE_R$time2/3600,units='secs') #km/h, dis?Š” km ?‹¨?œ„?‹ˆê¹? ë³„ë„ ê³„ì‚° ë¶ˆí•„?š”, ?›?˜   ì´ˆë‹¨?œ„ë¥? ?‹œê°„ë‹¨?œ„ë¡? ë§ì¶°ì¤?, time2?Š” ì´ˆë‹¨?œ„ 
    #??€?•ˆ1
    #?ˆ?Š¤?† ê·¸ë¨ ê·¸ë¦¬ê¸?
    #c <- hist(RSE_R$speed, main=main_rse[m], xlab="km/h", col="#80fd3d", breaks=seq(0, 100, 5))
    
   ggplot(data=RSE_R, aes(x = speed), xlab="km/h", col="#80fd3d") + geom_histogram(binwidth=5, fill="green", colour="black") + ggtitle(main_rse_temp) +
    theme(plot.title = element_text(hjust = 0.5)) + xlab("Speed(km/h)") + ylab("Count") + scale_x_continuous(limits = c(0, 100))
    ggsave(file=paste(main_rse_temp,"_",naljja,"_histogram2",".jpeg", sep="")) 
  }
}
