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


#RSE ????(??????3)?? ?????? ????(?????? ?????ϸ? 50??)
setwd("C:/Users/KOTI/Documents/2020 박용진/1. 자료분석")
RSE_SECTN_TABLE <-read.csv('RSE_ANAAREA_D3_v6.csv')
mainrse <- read.csv('main_rse.csv') 
#?д?�� ???? ???? ???? (15??:96, 30??: 48, 5??:288)
x <- (1440/30)
naljjas <- 20191204

#?? ?м? m in 1:length(main_rse_link)
for (d in 1:length(naljjas)) { 
  form = sprintf('ORT_RSE_COLCT_INFO_%s.csv', naljjas[d])
  data <- read.csv(file=form)
  data2 <- subset(data,select = c(OBE_ID,BEFORE_RSE_ID,RSE_ID,BEFORE_COLCT_YMDHMS,NOW_COLCT_YMDHMS,BEFORE_NOW_PROCESS_ERROR_CD,REG_DT)) #?ʿ??? ?͸? ��??
  data2 <- unique(data2) #?ߺ??Ǵ? row ��?? 
  data2_erase <- data2[which(data2$BEFORE_NOW_PROCESS_ERROR_CD=='1305'),] #???? ?? ��??(1303 ��??, 1305 ????)
  data2_erase$"RSE_SECTN" <- NA 
  data2_erase$"RSE_SECTN" <- paste(data2_erase$BEFORE_RSE_ID,data2_erase$RSE_ID,sep='') #?ο? ??ġ?? 
  data3 <- filter(data2_erase, RSE_ID == "RSE8069"| RSE_ID == "RSE7068"|RSE_ID =="RSE7058" |RSE_ID =="RSE7059" | RSE_ID =="RSE7109" | RSE_ID =="RSE7120" | RSE_ID =="RSE7097" | RSE_ID =="RSE7121" | RSE_ID =="RSE7124" | RSE_ID =="RSE7125"|RSE_ID == "RSE7194")
  data4 <- filter(data2_erase,BEFORE_RSE_ID == "RSE8069"| BEFORE_RSE_ID == "RSE7068"| BEFORE_RSE_ID =="RSE7058"| BEFORE_RSE_ID =="RSE7059"| BEFORE_RSE_ID =="RSE7109"| BEFORE_RSE_ID =="RSE7120"| BEFORE_RSE_ID =="RSE7097"| BEFORE_RSE_ID =="RSE7121"| BEFORE_RSE_ID =="RSE7124"| BEFORE_RSE_ID =="RSE7125"| BEFORE_RSE_ID =="RSE7194")
  
  chosendata <- list(data3,data4) #2???? ???????��???�� ??ģ?? 
  data5 <- do.call("rbind", chosendata)
  data5 <- unique(data5)
  
  data6 <- merge.data.frame(RSE_SECTN_TABLE,data5,by=c("RSE_SECTN")) #RSE?Ÿ??? ???õ? ???ϰ? ??ġ??(Ư¡: RSE?Ÿ??? ???õ??? ??�� Row?? ??��??) (????: ??ũ?? ?Ÿ? ??�� ?߰??ϱ? ��??) 
  
  #??¥ ?? ?ð? ??ȯ 
  #data6$NOW_COLCT_YMDHMS2 <- as.POSIXct(data6$NOW_COLCT_YMDHMS, format='%Y%m%d%H%M%S', origin= "1970-01-01", tz="UTC")
  #data6$BEFORE_COLCT_YMDHMS2 <- as.POSIXct(data6$BEFORE_COLCT_YMDHMS, format='%Y%m%d%H%M%S', origin= "1970-01-01", tz="UTC")
  data6$NOW_COLCT_YMDHMS2 <- parse_date_time(data6$NOW_COLCT_YMDHMS, orders = "Ymd HMS")
  data6$BEFORE_COLCT_YMDHMS2 <- parse_date_time(data6$BEFORE_COLCT_YMDHMS, orders = "Ymd HMS") 
  data6$"time2" <- NA  
  data6$"time2" <- data6$NOW_COLCT_YMDHMS2 - data6$BEFORE_COLCT_YMDHMS2 #RSE?? ?ð? ?߰?(??)
  data6$"date" <- NA
  data6$"date" <- as.Date(data6$NOW_COLCT_YMDHMS2) 
  data6$"time" <- NA
  data6$"time" <- format(as.POSIXct(data6$NOW_COLCT_YMDHMS2) ,format = "%H:%M:%S")
  data6$"timegroup" <- NA
  data6 <- rbind(data6[which(!data6$time2 >= 300),],data6[is.na(data6$time2),])
  
  #?ð? ???? ??????(30??), x?? 48?? ?׷?(30?? ????)
  time_interval <- format( seq.POSIXt(as.POSIXct(Sys.Date()), as.POSIXct(Sys.Date()+1), by = "30 min"), "%H:%M:%S", tz="GMT")
  time_interval <- as.data.frame.character(time_interval)
  time_interval <- time_interval[-1,]
  row_num <-data.frame(tg = c(1:x))
  time_interval <- cbind(row_num,time_interval)
  
  #?ð??뺰 ?׷? ?? ?߰?(30?? ?׷?), timegroup�� , tg?? 30?д?�� ?׷?
  for (i in 1:nrow(data6)) {
    tmp <- as.numeric(substr(data6$time[i],4,5))
    if (30>tmp & tmp>=0) { data6$timegroup[i] <- 1
    } else if(60>tmp & tmp>=30){ data6$timegroup[i] <- 2
    }
  }
  for (i in 1:nrow(data6)) {
    data6$tg[i] <- 2*as.numeric(substr(data6$time[i],1,2)) + data6$timegroup[i]
  }
  
  #RSE_SECTN_TABLE ?? data6?? ???? RSE??ũ?? ��?? ?ϱ? #merge.data.frame(RSE_R,time_interval,by=c("tg"))
  RSE_CHOSEN <- as.data.frame(table(data6$RSE_SECTN)) # data6?? ?ִ? RSESECTION ?? ?���?? 
  colnames(RSE_CHOSEN)[1] <- "RSE_SECTN" #(?? ?̸? ?ٲٱ?)##??
  RSE_SECTN_TABLE2 <- merge.data.frame(RSE_CHOSEN,RSE_SECTN_TABLE,by=c("RSE_SECTN")) #?Ÿ?ǥ???? ǥ(RSE_SECTN_TABLE)?? ��???ϴ? RSESECTION�� ??ġ??(by column)
  # RSE SECTN?? FREQ?? 0?? ?ƴ? ???츸 ?ɷ????? 
  main_rse1 <- NA
  main_rse1 <- data.frame(main_rse1)
  for (j in 1:nrow(RSE_SECTN_TABLE2)) {
    if (RSE_SECTN_TABLE2$Freq[j]>"0") { main_rse1[j,1] <- RSE_SECTN_TABLE2$RSE_SECTN[j]
    }
  }
  #????1
  #?????? 0?? ?͵? ??Ÿ???? (? ??ũ?? ?????? ?? ???????? ?? ?? ??��)
  #RSE_SECTN_TABLE3 <- RSE_SECTN_TABLE2[which(!RSE_SECTN_TABLE2$Freq=='0'),]
  RSE_SECTN_TABLE3 <- RSE_SECTN_TABLE2[c(order(RSE_SECTN_TABLE2$No)),]
  main_rse <- factor(RSE_SECTN_TABLE3$RSE_SECTN)
  rownames(RSE_SECTN_TABLE3) <-  seq(length=nrow(RSE_SECTN_TABLE3))
  RSE_SECTN_TABLE3 <- RSE_SECTN_TABLE3[order(RSE_SECTN_TABLE3[,3]),]
  
  #(data6)RSE??ũ?? ??¥???? ????
  resultRSELINK <-  as.data.frame(table(data6$RSE_SECTN))
  resultRSELINK$date <- NA
  resultRSELINK$date <- naljjas[d] #3???? ??¥ ?߰?(ǥ??)
  colnames(resultRSELINK)[1] <-  "RSE_SECTN"
  resultRSELINK <-  merge.data.frame(resultRSELINK,RSE_SECTN_TABLE,by=c("RSE_SECTN"))
  resultRSELINK <- resultRSELINK %>% arrange(No)
  resultRSELINK <-  as.data.frame(resultRSELINK)
  form =sprintf('RSE_SECTION_%s.csv',naljjas[d])
  fwrite(resultRSELINK, file=form)
  
  #???⺰ ?????? 30?к?, RSE??ũ?? ???뷮 ???ϱ?
  #???? ?? ?ϳ?. #288???? column ?߰? 
  cn<- time_interval$time_interval
  for (k in 1:length(cn)){
    RSE_SECTN_TABLE3 [,7+k]<- NA
    colnames(RSE_SECTN_TABLE3)[7+k] <- k
  }
  
  #???⺰ ?????? 30?к?, RSE??ũ?? ???뷮 ???ϱ?
  #?ش? ???? ��?ǿ? ?´? row???? ?ֱ? 
  RSE_SECTN_TABLE_TRAFFIC <- RSE_SECTN_TABLE3
  for (a in 1:nrow(RSE_SECTN_TABLE)) {
    for (b in 1:x) {
      RSE_SECTN_TABLE_TRAFFIC[a,7+b] <- length(which((data6$tg==b) & (data6$No==a)))
    }
  }
  #?? ?̸?�� 30?? ??��?? ?ٲٱ?
  for (k in 1:length(cn)){
    colnames(RSE_SECTN_TABLE_TRAFFIC)[k+7] <- as.character(cn[k])
  }
  #???? ????(???뷮 15?к? rse link?? ????)
  form =sprintf('RSE_SECTION_TRAFFIC(30min.RSELINK)_%s.csv',naljjas[d])
  fwrite(RSE_SECTN_TABLE_TRAFFIC, file=form)
  
  # ???? ?ӵ??? ???ϱ? (15?к?, RSE ??ũ??)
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
  #?? ?̸?�� 15?? ??��?? ?ٲٱ?
  for (k in 1:length(cn)){
    colnames(RSE_SECTN_TABLE_SPEED)[7+k] <- as.character(cn[k])
  }
  #???? ????(?ӵ? 15?к? rse link?? ????)
  form =sprintf('RSE_SECTION_SPEED(30min.RSELINK)_%s.csv',naljjas[d])
  fwrite(RSE_SECTN_TABLE_SPEED, file=form)
  
  #???? ?߰??? ??
  #?߰? ?ӵ??? ???ϱ? (15?к?, RSE ??ũ??)
  RSE_SECTN_TABLE_median_SPEED <-RSE_SECTN_TABLE3
  for (a in 1:nrow(RSE_SECTN_TABLE)) {
    for (b in 1:x) {
      RSE_SECTN_TABLE_median_SPEED[a,7+b] <- round(median(data6$speed[data6$tg==b & data6$No==a]),2)
    }
  }
  #?? ?̸?�� 30?? ??��?? ?ٲٱ?
  for (k in 1:length(cn)){
    colnames(RSE_SECTN_TABLE_median_SPEED)[7+k] <- as.character(cn[k])
  }
  #???? ????(?߰??ӵ??? 30?к? rse link?? ????)
  form =sprintf('RSE_SECTION_median_SPEED(30min.RSELINK)_%s.csv',naljjas[d])
  fwrite(RSE_SECTN_TABLE_median_SPEED, file=form)
  #mnist ?????? ??ȯ
  mn <- t(RSE_SECTN_TABLE_median_SPEED)
  
  naljjas[d]_mn <-  as.data.frame(mn)
  
  
  
  ##???? ???? ?ð??? ???ϱ? 
  RSE_SECTN_TABLE_TRAVELTIME <- RSE_SECTN_TABLE3
  for (a in 1:nrow(RSE_SECTN_TABLE)) {
    for (b in 1:x) {
      RSE_SECTN_TABLE_TRAVELTIME[a,7+b] <- round(mean(data6$time2[data6$tg==b & data6$No==a]),2)
    }
  }
  
  for (k in 1:length(cn)){
    colnames(RSE_SECTN_TABLE_TRAVELTIME)[7+k] <- as.character(cn[k])
  }
  #???? ????(?ӵ? 15?к? rse link?? ????)
  form =sprintf('RSE_SECTION_TRAVELTIME(30min.RSELINK)_%s.csv',naljjas[d])
  fwrite(RSE_SECTN_TABLE_TRAVELTIME, file=form)
  
  #?ִ? RSE ??ũ(RSE~RSE~)?θ? ??�� 
  #main_rse <- mainrse$main_rse
  #main_rse2 <- Reduce(intersect, list(data6$RSE_ID,main_rse))
  main_rse_link <- Reduce(intersect, list(data6$RSE_SECTN,RSE_SECTN_TABLE3$RSE_SECTN))
  
  # Graph  ?׸???
  for (m in 1:length(main_rse_link)) {
    main_rse_link_temp <- main_rse_link[m]
    #RSE_R�� ?????? ??ü  data ?? ?м? RSE?? ?ش??ϴ? ?͸? ?���?? 
    RSE_R <- filter(data6,RSE_SECTN %in% main_rse_link_temp)
    #15?? ?? ?߰? 
    RSE_R$time_interval <- NA
    RSE_R <- merge.data.frame(RSE_R,time_interval,by=c("tg"))
    RSE_R$speed <- NA
    RSE_R$speed <- (RSE_R$dis)/as.double(RSE_R$time2/3600,units='secs') #km/h, dis?? km ??��?ϱ? ???? ???? ???ʿ?, ????   ?ʴ?��?? ?ð???��?? ??????, time2?? ?ʴ?�� 
    y <- table(RSE_R$tg)
    y <- data.frame(y)
    colnames(y)[1] <- "tg"
    colnames(y)[2] <- "traffic"
    RSE_R2 <- merge.data.frame(RSE_R,y,by=c("tg"))
    RSE_R %>% arrange(time_interval.y) #?��?????��?? ��??
    RSE_R2 %>% arrange(time_interval.y) #?��?????��?? ��??
    RSE_R3 <- subset(RSE_R2,select = c(time_interval.y,traffic))
    RSE_R4<- unique(RSE_R3)
    row.names(RSE_R4) <- NULL
    
    #???? ????
    #result=RSE_R
    #form = sprintf('Result_%s_%s.csv', main_rse_temp, naljja)
    #fwrite(result, file = form)
    p <- ggplot(RSE_R, aes(x = time_interval.y, y=time2)) + geom_boxplot(width=0.8, outlier.size=3, outlier.shape=16,outlier.colour="red") +stat_summary(fun.y=mean, geom="point", shape=23, size=4)+ggtitle(paste(main_rse_link_temp,"_",naljjas[d],"_통행시간", sep="")) + scale_y_continuous(limits=c(0, 300)) + labs(x="시간(30분 단위)",y="시간(초)")+theme(axis.text.x=element_text (size=12,angle=90,hjust=1,vjust=0.5),axis.text.y = element_text(size=18),plot.title = element_text(size=25),axis.title.y=element_text(colour="black",size=30),axis.title.x = element_text(colour="black",size=30))
    p <- ggsave(file=paste(main_rse_link_temp,"_",naljjas[d],"_traveltime",".jpeg", sep=""), width = 30, height = 20) 
    
    q <- ggplot(RSE_R, aes(x = time_interval.y, y=speed)) + geom_boxplot(width=0.8, outlier.size=3, outlier.shape=16, outlier.colour="red") +stat_summary(fun.y=mean, geom="point", shape=23, size=4)+ggtitle(paste(main_rse_link_temp,"_",naljjas[d],"_속도", sep="")) + labs(x="시간(30분 단위)",y="속도(km/h)")+theme(axis.text.x=element_text(size=12,angle=90,hjust=1,vjust=0.5),axis.text.y = element_text(size=19),plot.title = element_text(size=25),axis.title.y=element_text(colour="black",size=30),axis.title.x = element_text(colour="black",size=30)) +scale_y_continuous(limits=c(0, 100))
    q <- ggsave(file=paste(main_rse_link_temp,"_",naljjas[d],"_speed",".jpeg", sep=""), width = 30, height = 20)
    
    r <- ggplot(RSE_R4, aes(time_interval.y,traffic, group=1)) + ggtitle(paste(main_rse_link_temp,"_",naljjas[d],"_교통량", sep="")) + labs(x="시간(30분 단위)", y="교통량(대수/30분)")+stat_summary(fun.y=mean, geom="point", shape=23, size=4)+theme(axis.text.x=element_text(size=12,angle=90,hjust=1,vjust=0.5),axis.text.y = element_text(size=19),plot.title = element_text(size=25),axis.title.y=element_text(colour="black",size=30),axis.title.x = element_text(colour="black",size=30)) + scale_y_continuous(limits=c(0,500)) +geom_line()+geom_point()
    r <- ggsave(file=paste(main_rse_link_temp,"_",naljjas[d],"_traffic",".jpeg", sep=""), width = 30, height = 20)
  }
}

