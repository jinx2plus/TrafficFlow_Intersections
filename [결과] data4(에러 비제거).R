rm(list=ls()) # erase all
install.packages("dplyr")
library("dplyr") 
install.packages("pacman")
library(pacman)
p_load("DataCombine","data.table","lubridate","dplyr") 
install.packages("ggplot2")
library(ggplot2)
install.packages('bit64')
library(bit64)
install.packages("data.table")
library("data.table")
library(scales)
library(lubridate)
install.packages("plyr")
install.packages("ggthemes")
library(ggthemes)
library(tidyverse)

setwd("C:/Users/YJP/Documents/2019 박용진/1. 자료분석/2. data 분석 #2")

data <- read.csv('ORT_RSE_COLCT_INFO_20180405.csv')
data <- as.data.frame(data)
unique(data)
RSE_SECTN2 <-read.csv('대전RSE분석대상지20190514.csv')
RSE_SECTN2$"RSE_SECTN" <- NA 
RSE_SECTN2$RSE_SECTN <- paste(RSE_SECTN$Start,RSE_SECTN$End) #두행을 합쳐 하나의 행 추가

data41 <- subset(data,select = c(OBE_ID,BEFORE_RSE_ID,RSE_ID,BEFORE_COLCT_YMDHMS,NOW_COLCT_YMDHMS,BEFORE_NOW_PROCESS_ERROR_CD)) #필요한 것만 정렬
unique(data41)

data41$"RSE_SECTN" <- NA 
data41$"RSE_SECTN" <- paste(data41$BEFORE_RSE_ID,data41$RSE_ID)
data41$sel <- NA
data41$sel=ifelse(data41$BEFORE_RSE_ID%in%c("RSE7205", "RSE7388", "RSE7216"),1,ifelse (data41$RSE_ID%in%c("RSE7205", "RSE7388", "RSE7216"),1,0)) #두 열 중 조건을 충족하는 행의 끝 행에 1 표시 아니면 0
data41<-data41[!(data41$sel=="0"),]

#날짜 및 시간 변환 
library(lubridate)
data41$NOW_COLCT_YMDHMS <- parse_date_time(data41$NOW_COLCT_YMDHMS, orders = "Ymd HMS")
data41$BEFORE_COLCT_YMDHMS <- parse_date_time(data41$BEFORE_COLCT_YMDHMS, orders = "Ymd HMS")
data41$"time2" <- NA #"time"열 추가 
data41$"time2" <- data41$NOW_COLCT_YMDHMS - data41$BEFORE_COLCT_YMDHMS
data41$"date" <- NA
data41$"date" <- as.Date(data41$NOW_COLCT_YMDHMS)
data41$"time" <- NA
data41$"time" <- format(as.POSIXct(data41$NOW_COLCT_YMDHMS) ,format = "%H:%M:%S")

#행별 RSE간 거리 추가  (일부 정확한 RSE  거리는 모르는게 있어서 아직 보류)
data4 <- data41 
data4 <- data.frame(data4)
data4 <- merge.data.frame(RSE_SECTN,data41,by=c("RSE_SECTN")) #

#시간 간격 나누기(15분), x축 64개 그룹(15분 간격)
time_interval <- format( seq.POSIXt(as.POSIXct(Sys.Date()), as.POSIXct(Sys.Date()+1), by = "15 min"),
                         "%H:%M:%S", tz="GMT")
time_interval <- as.data.frame.character(time_interval)
time_interval <- time_interval[-1,] ;time_interval
time_interval <- as.data.frame.character(time_interval)
class(time_interval)
time_interval <- cbind(1:96,time_interval)
colnames(time_interval) <- c("tg","time_interval") #첫째열의 이름을 tg로 바꾸기 

for (i in 1:nrow(data4)) {
  tmp <- as.numeric(substr(data4$time[i],4,5))
  if (15>tmp & tmp>=0) { data4$timegroup[i] <- 1
  } else if(30>tmp & tmp >=15){ data4$timegroup[i] <- 2
  } else if(45>tmp & tmp>=30){ data4$timegroup[i] <- 3
  } else {
    data4$timegroup[i] <- 4 
  }
}

for (i in 1:nrow(data4)) {
  data4$tg[i] <- 4*as.numeric(substr(data4$time[i],1,2)) + data4$timegroup[i]
}

#결과 저장(미완성) 
mat =onedaytime
form=sprintf('Result_%s_%s.csv',RSE_temp, Current_date)
fwrite(mat,file =form)

#graph 그리기 
library(scales)
library(ggplot2)
library(ggthemes)

for (i in 1:RSE_SECTN$RSE_SECTN[i]) {
  #RSE 별 정리 (RSExxxx RSExxxx) 입력!
  [i] <- NA
  [i] <- as.data.frame([i])
  [i] <- data4[which(data4$RSE_SECTN=='[i]'),]
  
  #15분 열 추가 
  [i]$time_interval <- NA
  [i] <- merge.data.frame([i],time_interval,by=c("tg"))
  
  [i]$speed <- NA
  [i]$speed <- ([i]$dis)/([i]$time2/3600) #km/h, dis는 km 단위니까 별도 계산 불필요, 원래 초단위를 시간단위로 맞춰줌
  [i] %>% arrange(time_interval)
  
  #x축 순서 정리 
  unique([i])
  p <- ggplot([i], aes(x = time_interval.y, y=time2)) + geom_boxplot(width=0.8, outlier.size=3, outlier.shape=16, outlier.colour="red", las=2) +stat_summary(fun.y=mean, geom="point", shape=23, size=4)+ggtitle("[i],20180401,15분별 통행시간") + scale_y_continuous(limits=c(0, 300)) + labs(x="시간(15분 단위)",y="시간(초)")+theme(axis.text.x=element_text(size=12,angle=90,hjust=1,vjust=0.5),axis.text.y = element_text(size=19),plot.title = element_text(size=25)) 
  p
  p <- ggsave(file="C:/Users/YJP/Documents/2019 박용진/1. 자료분석/20190423 RSE data/20190429 data 분석 #1/traveltime_[i].jpg", width = 30, height = 20)
  
  q <- ggplot([i], aes(x = time_interval.y, y=speed)) + geom_boxplot(width=0.8, outlier.size=3, outlier.shape=16, outlier.colour="red") +stat_summary(fun.y=mean, geom="point", shape=23, size=4)+ggtitle("[i],20180401,15분별 속도") + labs(x="시간(15분 단위)",y="속도(km/h)")+theme(axis.text.x=element_text(size=12,angle=90,hjust=1,vjust=0.5),axis.text.y = element_text(size=19),plot.title = element_text(size=25)) +scale_y_continuous(limits=c(0, 125))
  q 
  q <- ggsave(file="C:/Users/YJP/Documents/2019 박용진/1. 자료분석/20190423 RSE data/20190429 data 분석 #1/speed_[i].jpg", width = 30, height = 20)
}

#RSE별 구분
ggplot(data2, aes(x=as.POSIXct(as.numeric(as.character(data2$time,origin ="%H:%M:%S"))), y=as.POSIXct(as.numeric(as.character(data2$time2,origin="%s"))))) 

