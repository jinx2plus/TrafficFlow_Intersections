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
#mnist ????
install.packages("keras")
library(keras)

setwd("C:/Users/User/Documents/KOTI/20191206 µ¥ÀÌÅÍ ºĞ¼®/12¿ù µ¥Ÿæ")
#RSE_SECTN_TABLE <-read.csv('RSE_ANAAREA_D3_v6.csv')
mainrse <- read.csv('main_rse.csv')
#?¬Õ? ???? ???? ???? (15??:96, 30??: 48, 5??:288)  5ºĞ ´ÜÀ§
x <- (1440/5)
naljjas <- 20191203
datalist =list()
#?? ?¬Ş? m in 1:length(main_rse_link)

for (d in 1:length(naljjas)) {
  form = sprintf('ORT_RSE_COLCT_INFO_%s.csv', naljjas[d])
  data <- read.csv(file=form)
  data2 <- subset(data,select = c(OBE_ID,BEFORE_RSE_ID,RSE_ID,BEFORE_COLCT_YMDHMS,NOW_COLCT_YMDHMS,BEFORE_NOW_PROCESS_ERROR_CD,REG_DT)) #?Ê¿??? ?Í¸? ï¿½ï¿½??
  data2 <- unique(data2) #?ßº??Ç´? row ï¿½ï¿½?? 
  data2_erase <- data2[which(data2$BEFORE_NOW_PROCESS_ERROR_CD=='1305'),] #???? ?? ï¿½ï¿½??(1303 ï¿½ï¿½??, 1305 ????)
  data2_erase$"RSE_SECTN" <- NA 
  data2_erase$"RSE_SECTN" <- paste(data2_erase$BEFORE_RSE_ID,data2_erase$RSE_ID,sep='') #?Î¿? ??Ä¡?? 
  data3 <- filter(data2_erase, RSE_ID == "RSE8069"| RSE_ID == "RSE7068"|RSE_ID =="RSE7058" |RSE_ID =="RSE7059" | RSE_ID =="RSE7109" | RSE_ID =="RSE7120" | RSE_ID =="RSE7097"| RSE_ID == "RSE7121"|RSE_ID =="RSE7124" |RSE_ID =="RSE7125" |RSE_ID =="RSE7194")
  data4 <- filter(data2_erase, BEFORE_RSE_ID == "RSE8069"| BEFORE_RSE_ID == "RSE7068"|BEFORE_RSE_ID =="RSE7058" |BEFORE_RSE_ID =="RSE7059" | BEFORE_RSE_ID =="RSE7109" | BEFORE_RSE_ID =="RSE7120" | BEFORE_RSE_ID =="RSE7097"| BEFORE_RSE_ID =="RSE7121"| BEFORE_RSE_ID =="RSE7124"| BEFORE_RSE_ID =="RSE7125"| BEFORE_RSE_ID =="RSE7194")
  chosendata <- list(data3,data4) #2???? ???????ï¿½ï¿½???ï¿½ï¿½ ??Ä£?? 
  data5 <- do.call("rbind", chosendata)
  data5 <- unique(data5)
  #RSE_SECTN ¸µÅ© ¸ğÀ½¿¡¼­ "aa"¿¡ ÇØ´çÇÏ´Â ¸µÅ© »Ì±â
  #±âÁ¸½Ä: read.csv('RSE_ANAAREA_D3_v6.csv')
  RSE_SECTN_LIST <- read.csv('RSE_SECTN.csv')
  bb <- c(data5$RSE_SECTN)
  bb <- unique(bb)
  
  RSE_LIST =list()
  
  for (f in 1:length(bb)) {
    RSE_LIST[[f]] <-  data.frame(filter(RSE_SECTN_LIST,RSE_SECTN == bb[f]))
  }
  
  datalist[[d]]<- data.frame(RSE_LIST)
  RSE_SECTN <- data.frame(matrix(nrow=length(bb),ncol=5))
  RSE_SECTN <- rbindlist(RSE_LIST)
  RSE_SECTN_TABLE <- data.frame(matrix(nrow=length(bb),ncol=1))
  colnames(RSE_SECTN_TABLE)[1] <- "No"
  for (g in 1: length(bb)) {
    RSE_SECTN_TABLE[g,1] <- g
  }
  RSE_SECTN_TABLE <- data.frame(RSE_SECTN_TABLE)
  RSE_SECTN_TABLE <- cbind(RSE_SECTN_TABLE,RSE_SECTN)
  #RSE_SECTN <- RSE_SECTN_LIST %>% RSE_SECTN(bb)
  
  data6 <- merge.data.frame(RSE_SECTN_TABLE,data5,by=c("RSE_SECTN")) #RSE?Å¸??? ???Ãµ? ???Ï°? ??Ä¡??(Æ¯Â¡: RSE?Å¸??? ???Ãµ??? ??ï¿½ï¿½ Row?? ??ï¿½ï¿½??) (????: ??Å©?? ?Å¸? ??ï¿½ï¿½ ?ß°??Ï±? ï¿½ï¿½??) 
  
  #??Â¥ ?? ?Ã°? ??È¯ 
  #data6$NOW_COLCT_YMDHMS2 <- as.POSIXct(data6$NOW_COLCT_YMDHMS, format='%Y%m%d%H%M%S', origin= "1970-01-01", tz="UTC")
  #data6$BEFORE_COLCT_YMDHMS2 <- as.POSIXct(data6$BEFORE_COLCT_YMDHMS, format='%Y%m%d%H%M%S', origin= "1970-01-01", tz="UTC")
  data6$NOW_COLCT_YMDHMS2 <- parse_date_time(data6$NOW_COLCT_YMDHMS, orders = "Ymd HMS")
  data6$BEFORE_COLCT_YMDHMS2 <- parse_date_time(data6$BEFORE_COLCT_YMDHMS, orders = "Ymd HMS") 
  data6$"time2" <- NA  
  data6$"time2" <- data6$NOW_COLCT_YMDHMS2 - data6$BEFORE_COLCT_YMDHMS2 #RSE?? ?Ã°? ?ß°?(??)
  data6$"date" <- NA
  data6$"date" <- as.Date(data6$NOW_COLCT_YMDHMS2) 
  data6$"time" <- NA
  data6$"time" <- format(as.POSIXct(data6$NOW_COLCT_YMDHMS2) ,format = "%H:%M:%S")
  data6$"timegroup" <- NA
  data6 <- rbind(data6[which(!data6$time2 >= 300),],data6[is.na(data6$time2),])
  
  #?Ã°? ???? ??????(30??), x?? 48?? ?×·?(30?? ????)
  time_interval <- format( seq.POSIXt(as.POSIXct(Sys.Date()), as.POSIXct(Sys.Date()+1), by = "5 min"), "%H:%M:%S", tz="GMT")
  time_interval <- as.data.frame.character(time_interval)
  time_interval <- time_interval[-1,]
  row_num <-data.frame(tg = c(1:x))
  time_interval <- cbind(row_num,time_interval)
  
  #?Ã°??ëº? ?×·? ?? ?ß°?(30?? ?×·?), timegroupï¿½ï¿½ , tg?? 30?Ğ´?ï¿½ï¿½ ?×·?
  for (i in 1:nrow(data6)) {
    tmp <- as.numeric(substr(data6$time[i],4,5))
    if (5>tmp & tmp>=0) { data6$timegroup[i] <- 1
    } else if (10>tmp & tmp>=5) { data6$timegroup[i] <- 2
    } else if (15>tmp & tmp>=10) { data6$timegroup[i] <- 3
    } else if (20>tmp & tmp>=15) { data6$timegroup[i] <- 4
    } else if (25>tmp & tmp>=20) { data6$timegroup[i] <- 5
    } else if (30>tmp & tmp>=25) { data6$timegroup[i] <- 6
    } else if (35>tmp & tmp>=30) { data6$timegroup[i] <- 7
    } else if (40>tmp & tmp>=35) { data6$timegroup[i] <- 8
    } else if (45>tmp & tmp>=40) { data6$timegroup[i] <- 9
    } else if (50>tmp & tmp>=45) { data6$timegroup[i] <- 10
    } else if (55>tmp & tmp>=50) { data6$timegroup[i] <- 11
    } else { data6$timegroup[i] <- 12
    }
  }
    
  for (i in 1:nrow(data6)) {
    data6$tg[i] <- 12*as.numeric(substr(data6$time[i],1,2)) + data6$timegroup[i]
  }
  
  #RSE_SECTN_TABLE ?? data6?? ???? RSE??Å©?? ï¿½ï¿½?? ?Ï±? #merge.data.frame(RSE_R,time_interval,by=c("tg"))
  RSE_CHOSEN <- as.data.frame(table(data6$RSE_SECTN)) # data6?? ?Ö´? RSESECTION ?? ?ï¿½ï¿½ï¿??? 
  colnames(RSE_CHOSEN)[1] <- "RSE_SECTN" #(?? ?Ì¸? ?Ù²Ù±?)##??
  RSE_SECTN_TABLE2 <- merge.data.frame(RSE_CHOSEN,RSE_SECTN_TABLE,by=c("RSE_SECTN")) #?Å¸?Ç¥???? Ç¥(RSE_SECTN_TABLE)?? ï¿½ï¿½???Ï´? RSESECTIONï¿½ï¿½ ??Ä¡??(by column)
  # RSE SECTN?? FREQ?? 0?? ?Æ´? ???ì¸? ?É·????? 
  main_rse1 <- NA
  main_rse1 <- data.frame(main_rse1)
  for (j in 1:nrow(RSE_SECTN_TABLE2)) {
    if (RSE_SECTN_TABLE2$Freq[j]>"0") { main_rse1[j,1] <- RSE_SECTN_TABLE2$RSE_SECTN[j]
    }
  }
  #????1
  #?????? 0?? ?Íµ? ??Å¸???? (?î¶? ??Å©?? ?????? ?? ???????? ?? ?? ??ï¿½ï¿½)
  #RSE_SECTN_TABLE3 <- RSE_SECTN_TABLE2[which(!RSE_SECTN_TABLE2$Freq=='0'),]
  RSE_SECTN_TABLE3 <- RSE_SECTN_TABLE2[c(order(RSE_SECTN_TABLE2$No)),]
  main_rse <- factor(RSE_SECTN_TABLE3$RSE_SECTN)
  rownames(RSE_SECTN_TABLE3) <-  seq(length=nrow(RSE_SECTN_TABLE3))
  RSE_SECTN_TABLE3 <- RSE_SECTN_TABLE3[order(RSE_SECTN_TABLE3[,3]),]
  
  #(data6)RSE??Å©?? ??Â¥???? ????
  resultRSELINK <-  as.data.frame(table(data6$RSE_SECTN))
  resultRSELINK$date <- NA
  resultRSELINK$date <- naljjas[d] #3???? ??Â¥ ?ß°?(Ç¥??)
  colnames(resultRSELINK)[1] <-  "RSE_SECTN"
  resultRSELINK <-  merge.data.frame(resultRSELINK,RSE_SECTN_TABLE,by=c("RSE_SECTN"))
  resultRSELINK <- resultRSELINK %>% arrange(No)
  resultRSELINK <-  as.data.frame(resultRSELINK)
  form =sprintf('RSE_SECTION_%s.csv',naljjas[d])
  fwrite(resultRSELINK, file=form)
  
  #???âº? ?????? 30?Ğº?, RSE??Å©?? ???ë·? ???Ï±?
  #???? ?? ?Ï³?. #288???? column ?ß°? 
  cn<- time_interval$time_interval
  for (k in 1:length(cn)){
    RSE_SECTN_TABLE3 [,7+k]<- NA
    colnames(RSE_SECTN_TABLE3)[7+k] <- k
  }
  
  #???âº? ?????? 30?Ğº?, RSE??Å©?? ???ë·? ???Ï±?
  #?Ø´? ???? ï¿½ï¿½?Ç¿? ?Â´? row???? ?Ö±? 
  RSE_SECTN_TABLE_TRAFFIC <- RSE_SECTN_TABLE3
  for (a in 1:nrow(RSE_SECTN_TABLE)) {
    for (b in 1:x) {
      RSE_SECTN_TABLE_TRAFFIC[a,7+b] <- length(which((data6$tg==b) & (data6$No==a)))
    }
  }
  #?? ?Ì¸?ï¿½ï¿½ 30?? ??ï¿½ï¿½?? ?Ù²Ù±?
  for (k in 1:length(cn)){
    colnames(RSE_SECTN_TABLE_TRAFFIC)[k+7] <- as.character(cn[k])
  }
  #???? ????(???ë·? 15?Ğº? rse link?? ????)
  form =sprintf('RSE_SECTION_TRAFFIC(5min.RSELINK)_%s.csv',naljjas[d])
  fwrite(RSE_SECTN_TABLE_TRAFFIC, file=form)
  
  # ???? ?Óµ??? ???Ï±? (15?Ğº?, RSE ??Å©??)
  RSE_SECTN_TABLE_SPEED <-RSE_SECTN_TABLE3
  data6$speed <- NA
  data6$speed <-(data6$dis)/as.double(data6$time2/3600,units='secs')
  data6$speed <- round(data6$speed,2)
  for (a in 1:nrow(RSE_SECTN_TABLE)) {
    for (b in 1:x) {
      RSE_SECTN_TABLE_SPEED[a,7+b] <- round(mean(data6$speed[data6$tg==b & data6$No==a]),2)
    }
  }
  data6 <- filter(data6,speed<=100)
  data6 <- filter(data6,speed>=0)
  #?? ?Ì¸?ï¿½ï¿½ 15?? ??ï¿½ï¿½?? ?Ù²Ù±?
  for (k in 1:length(cn)){
    colnames(RSE_SECTN_TABLE_SPEED)[7+k] <- as.character(cn[k])
  }
  #???? ????(?Óµ? 15?Ğº? rse link?? ????)
  form =sprintf('RSE_SECTION_SPEED(5min.RSELINK)_%s.csv',naljjas[d])
  fwrite(RSE_SECTN_TABLE_SPEED, file=form)
  
  #???? ?ß°??? ??
  #?ß°? ?Óµ??? ???Ï±? (15?Ğº?, RSE ??Å©??)
  RSE_SECTN_TABLE_median_SPEED <-RSE_SECTN_TABLE3
  for (a in 1:nrow(RSE_SECTN_TABLE)) {
    for (b in 1:x) {
      RSE_SECTN_TABLE_median_SPEED[a,7+b] <- round(median(data6$speed[data6$tg==b & data6$No==a]),2)
    }
  }
  #?? ?Ì¸?ï¿½ï¿½ 30?? ??ï¿½ï¿½?? ?Ù²Ù±?
  for (k in 1:length(cn)){
    colnames(RSE_SECTN_TABLE_median_SPEED)[7+k] <- as.character(cn[k])
  }
  #???? ????(?ß°??Óµ??? 30?Ğº? rse link?? ????)
  form =sprintf('RSE_SECTION_median_SPEED(5min.RSELINK)_%s.csv',naljjas[d])
  fwrite(RSE_SECTN_TABLE_median_SPEED, file=form)
  #mnist ?????? ??È¯
  #?–‰?—´ ë°”ê¾¸ê¸?
  #NA°ªµéÀ» Ã¤¿ö¾ßÇÔ(º¸°£¹ı)
  for ()
  RSE_SECTN_TABLE_median_SPEED
  
  #»õ·Î µ¥ÀÌÅÍ Å×ÀÌºíÀ» ¸¸µé¾î¼­ (288°³ÀÇ Çà, 120°³ÀÇ ¿­-1ÀÏ)
  ae <-  data.table(mn[1:288,1:120])
    
  for (k in 1:ncol(mn)){
    colnames(mn)[k]<- mn[1,k]
  }
  mn <- mn[8:nrow(mn),]
  rownames(mn) <- time_interval$time_interval
  mn <- data.frame(mn)
  mn[1:288,21:120] <- NA
  
  for (z in 1:288){
    num <- as.numeric(z%%6)
    if (num==1) { mn[z,21:40]<- mn[z+1,1:20]
    }else if (num==2){mn[z-1,41:60]<- mn[z,1:20]
    }else if (num==3){mn[z-2,61:80]<- mn[z,1:20]
    }else if (num==4){mn[z-3,81:100]<- mn[z,1:20]
    }else if (num==5){mn[z-4,101:120]<- mn[z,1:20]
    } else { 
  }
}
  
  
  for (z in 1:nrow(mn)){
    num <- as.numeric(z%%6)
    if (num==1) { mn2[z,]<- mn[z,]
    }
  }
  
  mn2 <- mn[which(sum(mn$V21:mn$V50>0),]
  
  mn2 <- mn %>% filter(V48>0 | V49>0)
  
  #?—´ ?´ë¦? 30ë¶„ë‹¨?œ„
  time_interval <- format( seq.POSIXt(as.POSIXct(Sys.Date()), as.POSIXct(Sys.Date()+1), by = "30 min"), "%H:%M:%S", tz="GMT")
  time_interval <- as.data.frame.character(time_interval)
  time_interval <- time_interval[-1,]
  row_num <-data.frame(tg = c(1:48))
  time_interval <- cbind(row_num,time_interval)
  rownames(mn2) <- time_interval$time_interval
  #
  mn3 <- t(RSE_SECTN_TABLE_median_SPEED)
  mn3 <- data.frame(mn3)
  #for (k in 1:ncol(mn2)){
  #  colnames(mn2)[k]<- mn3[1,k]
  #}
  
  #mn<- mn[-c(z,z-1,z-2,z-3,z-4),]
  #mn <- unique(mn)
  
  mn2 <- data.frame(mn2)
  form =sprintf('RSE_SECTION_median_SPEED(5min)_%s.csv',naljjas[d])
  fwrite(mn2, file=form)
  datalist[[d]]<- data.frame(mn2)
  #?‚ ì§? ?´ë¦„ìœ¼ë¡? ??€?¥

  
  ##???? ???? ?Ã°??? ???Ï±? 
  RSE_SECTN_TABLE_TRAVELTIME <- RSE_SECTN_TABLE3
  for (a in 1:nrow(RSE_SECTN_TABLE)) {
    for (b in 1:x) {
      RSE_SECTN_TABLE_TRAVELTIME[a,7+b] <- round(mean(data6$time2[data6$tg==b & data6$No==a]),2)
    }
  }
  
  for (k in 1:length(cn)){
    colnames(RSE_SECTN_TABLE_TRAVELTIME)[7+k] <- as.character(cn[k])
  }
  #???? ????(?Óµ? 15?Ğº? rse link?? ????)
  form =sprintf('RSE_SECTION_TRAVELTIME(5min.RSELINK)_%s.csv',naljjas[d])
  fwrite(RSE_SECTN_TABLE_TRAVELTIME, file=form)
  
  #?Ö´? RSE ??Å©(RSE~RSE~)?Î¸? ??ï¿½ï¿½ 
  #main_rse <- mainrse$main_rse
  #main_rse2 <- Reduce(intersect, list(data6$RSE_ID,main_rse))
  main_rse_link <- Reduce(intersect, list(data6$RSE_SECTN,RSE_SECTN_TABLE3$RSE_SECTN))
  
}
out <-  rbindlist(datalist)
form =sprintf('RSE_SECTION_median_SPEED(5min)_integration_naljjas[1]_%s.csv',naljjas[d])
fwrite(out, file=form)

