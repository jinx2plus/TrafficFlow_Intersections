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

#RSE ??개(대상지3)로 적용한 파일(양방향 고려하면 50개)
#setwd("C:/Users/YJP/Documents/2019 박용진/1. 자료분석/2. data #9")
setwd("C:/Users/pc/Documents/신호과제")

RSE_SECTN_TABLE <-read.csv('RSE_ANAAREA_D3_v6.csv')
mainrse <- read.csv('main_rse.csv') 
#분단위 도출 관련 계산 (15분:96, 5분:288)
x <- 96
naljja <- 20191203

#본 분석
for (naljja in 20191203:20191204) {
  form = sprintf('ORT_RSE_COLCT_INFO_%s.csv', naljja)
  data <- read.csv(file=form)
  data2 <- subset(data,select = c(OBE_ID,BEFORE_RSE_ID,RSE_ID,BEFORE_COLCT_YMDHMS,NOW_COLCT_YMDHMS,BEFORE_NOW_PROCESS_ERROR_CD,REG_DT)) #필요한 것만 정렬
  data2 <- unique(data2) #중복되는 row 제거 
  data2_erase <- data2[which(data2$BEFORE_NOW_PROCESS_ERROR_CD=='1305'),] #에러 행 제거(1303 제거, 1305 선택)
  data2_erase$"RSE_SECTN" <- NA 
  data2_erase$"RSE_SECTN" <- paste(data2_erase$BEFORE_RSE_ID,data2_erase$RSE_ID,sep='') #두열 합치기 
  data3 <- filter(data2_erase, RSE_ID == "RSE8069"| RSE_ID == "RSE7068"|RSE_ID =="RSE7058" |RSE_ID =="RSE7059" | RSE_ID =="RSE7109" | RSE_ID =="RSE7120" | RSE_ID =="RSE7097" | RSE_ID =="RSE7121" | RSE_ID =="RSE7124" | RSE_ID =="RSE7125"|RSE_ID == "RSE7194")
  
  data4 <- filter(data2_erase,BEFORE_RSE_ID == "RSE8069"| BEFORE_RSE_ID == "RSE7068"| BEFORE_RSE_ID =="RSE7058"| BEFORE_RSE_ID =="RSE7059"| BEFORE_RSE_ID =="RSE7109"| BEFORE_RSE_ID =="RSE7120"| BEFORE_RSE_ID =="RSE7097"| BEFORE_RSE_ID =="RSE7121"| BEFORE_RSE_ID =="RSE7124"| BEFORE_RSE_ID =="RSE7125"| BEFORE_RSE_ID =="RSE7194")
  
  chosendata <- list(data3,data4) #2개의 데이터프레임을 합친다 
  data5 <- do.call("rbind", chosendata)
  data5 <- unique(data5)
  ###
  data6 <- merge.data.frame(RSE_SECTN_TABLE,data5,by=c("RSE_SECTN")) #RSE거리가 명시된 파일과 합치기(특징: RSE거리가 명시되지 않은 Row는 삭제됨) (목적: 링크별 거리 행을 추가하기 위함) 
  
  #날짜 및 시간 변환 
  #data6$NOW_COLCT_YMDHMS2 <- as.POSIXct(data6$NOW_COLCT_YMDHMS, format='%Y%m%d%H%M%S', origin= "1970-01-01", tz="UTC")
  #data6$BEFORE_COLCT_YMDHMS2 <- as.POSIXct(data6$BEFORE_COLCT_YMDHMS, format='%Y%m%d%H%M%S', origin= "1970-01-01", tz="UTC")
  data6$NOW_COLCT_YMDHMS2 <- parse_date_time(data6$NOW_COLCT_YMDHMS, orders = "Ymd HMS")
  data6$BEFORE_COLCT_YMDHMS2 <- parse_date_time(data6$BEFORE_COLCT_YMDHMS, orders = "Ymd HMS") 
  data6$"time2" <- NA  
  data6$"time2" <- data6$NOW_COLCT_YMDHMS2 - data6$BEFORE_COLCT_YMDHMS2 #RSE간 시간 추가(초)
  data6$"date" <- NA
  data6$"date" <- as.Date(data6$NOW_COLCT_YMDHMS2) 
  data6$"time" <- NA
  data6$"time" <- format(as.POSIXct(data6$NOW_COLCT_YMDHMS2) ,format = "%H:%M:%S")
  data6$"timegroup" <- NA
  data6 <- rbind(data6[which(!data6$time2 >= 300),],data6[is.na(data6$time2),])
  
  #시간 간격 나누기(15분), x축 64개 그룹(15분 간격)
  time_interval <- format( seq.POSIXt(as.POSIXct(Sys.Date()), as.POSIXct(Sys.Date()+1), by = "15 min"),
                           "%H:%M:%S", tz="GMT")
  time_interval <- as.data.frame.character(time_interval)
  time_interval <- time_interval[-1,]
  row_num <-data.frame(tg = c(1:x))
  time_interval <- cbind(row_num,time_interval)
  
  #시간대별 그룹 열 추가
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
  
  #조건 추가 
  #속도 열 추가
  data6$speed <- NA
  data6$speed <-(data6$dis)/as.double(data6$time2/3600,units='secs')
  data6$speed <- round(data6$speed,2)
  #데이터 제거 조건 (속도 speed 등등)
  data6 <- filter(data6,speed<=100)
  data6 <- filter(data6,speed>=0)
  
  #상위 하위 10% 제거
  #data6 <- data6 %>% arrange(speed)
  #y <- (nrow(data6)/10)
  #z <- 9*(nrow(data6)/10)
  #data6 <- data6[y:z,]  
  
  #RSE_SECTN_TABLE 중 data6에 없는 RSE링크는 제거 하기 #merge.data.frame(RSE_R,time_interval,by=c("tg"))
  RSE_CHOSEN <- as.data.frame(table(data6$RSE_SECTN)) # data6의 있는 RSESECTION 만 고르기 
  colnames(RSE_CHOSEN)[1] <- "RSE_SECTN" #(열 이름 바꾸기)##??
  RSE_SECTN_TABLE2 <- merge.data.frame(RSE_CHOSEN,RSE_SECTN_TABLE,by=c("RSE_SECTN")) #거리표기된 표(RSE_SECTN_TABLE)와 존재하는 RSESECTION을 합치기(by column)
  # RSE SECTN의 FREQ가 0이 아닌 경우만 걸러내기 
  main_rse1 <- NA
  main_rse1 <- data.frame(main_rse1)
  for (j in 1:nrow(RSE_SECTN_TABLE2)) {
    if (RSE_SECTN_TABLE2$Freq[j]>"0") { main_rse1[j,1] <- RSE_SECTN_TABLE2$RSE_SECTN[j]
    }
  }
  
  #대안1
  RSE_SECTN_TABLE3 <- RSE_SECTN_TABLE2[which(!RSE_SECTN_TABLE2$Freq=='0'),]
  RSE_SECTN_TABLE4 <- RSE_SECTN_TABLE3[c(order(RSE_SECTN_TABLE3$No)),]
  rownames(RSE_SECTN_TABLE4) <-  seq(length=nrow(RSE_SECTN_TABLE4))
  main_rse <- factor(RSE_SECTN_TABLE3$RSE_SECTN)
  rownames(RSE_SECTN_TABLE3) <-  seq(length=nrow(RSE_SECTN_TABLE3))
  RSE_SECTN_TABLE3 <- RSE_SECTN_TABLE3[order(RSE_SECTN_TABLE3[,3]),]
  
  #(data6)RSE링크를 날짜별로 저장
  resultRSELINK <-  as.data.frame(table(data6$RSE_SECTN))
  resultRSELINK$date <- NA
  resultRSELINK$date <- naljja #3열에 날짜 추가(표기)
  resultRSELINK <-  as.data.frame(resultRSELINK)
  form =sprintf('RSE_SECTION_%s.csv',naljja)
  fwrite(resultRSELINK, file=form)
  
  #방향별 교차로 15분별, RSE링크별 교통량 구하기
  #세팅 중 하나. #288개의 column 추가 
  cn<- time_interval$time_interval
  for (k in 1:length(cn)){
    RSE_SECTN_TABLE3 [,7+k]<- NA
    colnames(RSE_SECTN_TABLE3)[7+k] <- k
  }
  
  ##
  #방향별 교차로 15분별, RSE링크별 교통량 구하기
  #해당 셀에 조건에 맞는 row세서 넣기 
  RSE_SECTN_TABLE_TRAFFIC <- RSE_SECTN_TABLE3
  
  for (a in 1:nrow(RSE_SECTN_TABLE)) {
    for (b in 1:x) {
      RSE_SECTN_TABLE_TRAFFIC[a,7+b] <- length(which((data6$tg==b) & (data6$No==a)))
    }
  }
  #열 이름을 15분 단위로 바꾸기
  for (k in 1:length(cn)){
    colnames(RSE_SECTN_TABLE_TRAFFIC)[k+7] <- as.character(cn[k])
  }
  #파일 저장(교통량 15분별 rse link별 개수)
  form =sprintf('RSE_SECTION_TRAFFIC(15min.RSELINK)_%s.csv',naljja)
  fwrite(RSE_SECTN_TABLE_TRAFFIC, file=form)
  ##
  # 평균 속도값 구하기 (15분별, RSE 링크별)
  RSE_SECTN_TABLE_SPEED <-RSE_SECTN_TABLE3
  
  for (a in 1:nrow(RSE_SECTN_TABLE)) {
    for (b in 1:x) {
      RSE_SECTN_TABLE_SPEED[a,7+b] <- round(mean(data6$speed[data6$tg==b & data6$No==a]),2)
    }
  }
  
  #열 이름을 15분 단위로 바꾸기
  for (k in 1:length(cn)){
    colnames(RSE_SECTN_TABLE_SPEED)[7+k] <- as.character(cn[k])
  }
  #파일 저장(속도 15분별 rse link별 개수)
  form =sprintf('RSE_SECTION_SPEED(15min.RSELINK)_%s.csv',naljja)
  fwrite(RSE_SECTN_TABLE_SPEED, file=form)
  
  ##평균 통행 시간값 구하기 
  RSE_SECTN_TABLE_TRAVELTIME <- RSE_SECTN_TABLE3
  for (a in 1:nrow(RSE_SECTN_TABLE)) {
    for (b in 1:x) {
      RSE_SECTN_TABLE_TRAVELTIME[a,7+b] <- round(mean(data6$time2[data6$tg==b & data6$No==a]),2)
    }
  }
  for (k in 1:length(cn)){
    colnames(RSE_SECTN_TABLE_TRAVELTIME)[7+k] <- as.character(cn[k])
  }
  #파일 저장(속도 15분별 rse link별 개수)
  form =sprintf('RSE_SECTION_TRAVELTIME(15min.RSELINK)_%s.csv',naljja)
  fwrite(RSE_SECTN_TABLE_TRAVELTIME, file=form)
  
  # Graph  그리기(링크별 날짜별 그래프) 
  for (m in 1:length(main_rse)) {
    main_rse_temp <- main_rse[m]
    #RSE_R은 필터한 전체  data 중 분석 RSE에 해당하는 것만 고르기 
    RSE_R <- filter(data6,RSE_SECTN %in% main_rse_temp)
    #15분 열 추가 
    RSE_R$time_interval <- NA
    RSE_R <- merge.data.frame(RSE_R,time_interval,by=c("tg"))
    RSE_R$speed <- NA
    RSE_R$speed <- (RSE_R$dis)/as.double(RSE_R$time2/3600,units='secs') #km/h, dis는 km 단위니까 별도 계산 불필요, 원래   초단위를 시간단위로 맞춰줌, time2는 초단위 
    #대안1
    #히스토그램 그리기
    #c <- hist(RSE_R$speed, main=main_rse[m], xlab="km/h", col="#80fd3d", breaks=seq(0, 100, 5))
    
    ggplot(data=RSE_R, aes(x = speed), xlab="km/h", col="#80fd3d") + geom_histogram(binwidth=5, fill="green", colour="black") + ggtitle(main_rse_temp) +
    theme(plot.title = element_text(hjust = 0.5)) + xlab("Speed(km/h)") + ylab("Count") + scale_x_continuous(limits = c(0, 100))
    ggsave(file=paste(main_rse_temp,"_",naljja,"_histogram2",".jpeg", sep="")) 
  }
}
