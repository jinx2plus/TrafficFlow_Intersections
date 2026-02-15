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
#setwd("C:/Users/pc/Documents/신호과제")
setwd("C:/Users/cozyp/Downloads/신호과제 (4)")

RSE_SECTN_TABLE <-read.csv('RSE_ANAAREA_D3_v6.csv')
main_rse <- read.csv('main_rse.csv') 
#분단위 도출 관련 계산 (15분:96, 5분:288)
x <- 96
#naljja <- 20191203


for (m in 1:length(main_rse)) {
#본 분석
  # 20191203
  naljja <- 20191203
  form = sprintf('ORT_RSE_COLCT_INFO_1_%s.csv', naljja)
  data <- read.csv(file=form)
  data2 <- subset(data,select = c(OBE_ID,BEFORE_RSE_ID,RSE_ID,BEFORE_COLCT_YMDHMS,NOW_COLCT_YMDHMS,BEFORE_NOW_TRVL_TM, BEFORE_NOW_PROCESS_ERROR_CD,REG_DT)) #필요한 것만 정렬
  data2 <- unique(data2) #중복되는 row 제거 
  data2_erase <- data2[which(data2$BEFORE_NOW_PROCESS_ERROR_CD=='1305'),] #에러 행 제거(1303 제거, 1305 선택)
  data2_erase$"RSE_SECTN" <- NA 
  data2_erase$"RSE_SECTN" <- paste(data2_erase$BEFORE_RSE_ID,data2_erase$RSE_ID,sep='') #두열 합치기 
  data3 <- filter(data2_erase, RSE_ID == "RSE8069"| RSE_ID == "RSE7068"|RSE_ID =="RSE7058" |RSE_ID =="RSE7059" | RSE_ID =="RSE7109" | RSE_ID =="RSE7120" | RSE_ID =="RSE7097" | RSE_ID =="RSE7121" | RSE_ID =="RSE7124" | RSE_ID =="RSE7125"|RSE_ID == "RSE7194")
  #data3 <- data2_erase
  data4 <- filter(data2_erase,BEFORE_RSE_ID == "RSE8069"| BEFORE_RSE_ID == "RSE7068"| BEFORE_RSE_ID =="RSE7058"| BEFORE_RSE_ID =="RSE7059"| BEFORE_RSE_ID =="RSE7109"| BEFORE_RSE_ID =="RSE7120"| BEFORE_RSE_ID =="RSE7097"| BEFORE_RSE_ID =="RSE7121"| BEFORE_RSE_ID =="RSE7124"| BEFORE_RSE_ID =="RSE7125"| BEFORE_RSE_ID =="RSE7194")
  #data4 <- data2_erase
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
  data6 <- filter(data6,BEFORE_NOW_TRVL_TM<=500)
  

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
  
  
  
  
  
  
  #조건 추가 
  #속도 열 추가
  data6$speed <- NA
  data6$speed <-(data6$dis)/as.double(data6$time2/3600,units='secs')
  data6$speed <- round(data6$speed,2)
  #데이터 제거 조건 (속도 speed 등등)
  data6 <- filter(data6,speed<=120)
  data6 <- filter(data6,speed>=5)
  data6 <- filter(data6,BEFORE_NOW_TRVL_TM<=500)
  data6_1 <- data6
  
  
  naljja <- 20191204
  form = sprintf('ORT_RSE_COLCT_INFO_1_%s.csv', naljja)
  data <- read.csv(file=form)
  data2 <- subset(data,select = c(OBE_ID,BEFORE_RSE_ID,RSE_ID,BEFORE_COLCT_YMDHMS,NOW_COLCT_YMDHMS,BEFORE_NOW_TRVL_TM, BEFORE_NOW_PROCESS_ERROR_CD,REG_DT)) #필요한 것만 정렬
  data2 <- unique(data2) #중복되는 row 제거 
  data2_erase <- data2[which(data2$BEFORE_NOW_PROCESS_ERROR_CD=='1305'),] #에러 행 제거(1303 제거, 1305 선택)
  data2_erase$"RSE_SECTN" <- NA 
  data2_erase$"RSE_SECTN" <- paste(data2_erase$BEFORE_RSE_ID,data2_erase$RSE_ID,sep='') #두열 합치기 
  data3 <- filter(data2_erase, RSE_ID == "RSE8069"| RSE_ID == "RSE7068"|RSE_ID =="RSE7058" |RSE_ID =="RSE7059" | RSE_ID =="RSE7109" | RSE_ID =="RSE7120" | RSE_ID =="RSE7097" | RSE_ID =="RSE7121" | RSE_ID =="RSE7124" | RSE_ID =="RSE7125"|RSE_ID == "RSE7194")
  #data3 <- data2_erase
  data4 <- filter(data2_erase,BEFORE_RSE_ID == "RSE8069"| BEFORE_RSE_ID == "RSE7068"| BEFORE_RSE_ID =="RSE7058"| BEFORE_RSE_ID =="RSE7059"| BEFORE_RSE_ID =="RSE7109"| BEFORE_RSE_ID =="RSE7120"| BEFORE_RSE_ID =="RSE7097"| BEFORE_RSE_ID =="RSE7121"| BEFORE_RSE_ID =="RSE7124"| BEFORE_RSE_ID =="RSE7125"| BEFORE_RSE_ID =="RSE7194")
  #data4 <- data2_erase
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
  data6 <- filter(data6,BEFORE_NOW_TRVL_TM<=500)
  
  
  #조건 추가 
  #속도 열 추가
  data6$speed <- NA
  data6$speed <-(data6$dis)/as.double(data6$time2/3600,units='secs')
  data6$speed <- round(data6$speed,2)
  #데이터 제거 조건 (속도 speed 등등)
  data6 <- filter(data6,speed<=120)
  data6 <- filter(data6,speed>=5)
  data6 <- filter(data6,BEFORE_NOW_TRVL_TM<=500)
  data6_2 <- data6


  # Graph  그리기(링크별 날짜별 그래프) 
    main_rse_temp <- main_rse[m]
    #RSE_R은 필터한 전체  data 중 분석 RSE에 해당하는 것만 고르기 
    RSE_R_1 <- filter(data6_1,RSE_SECTN %in% main_rse_temp)
    #15분 열 추가 
    RSE_R_1$time_interval <- NA
   # RSE_R_1 <- merge.data.frame(RSE_R_1,time_interval,by=c("tg"))
    RSE_R_1$speed <- NA
    RSE_R_1$speed <- (RSE_R_1$dis)/as.double(RSE_R_1$time2/3600,units='secs') #km/h, dis는 km 단위니까 별도 계산 불필요, 원래   초단위를 시간단위로 맞춰줌, time2는 초단위 
    # Graph  그리기(링크별 날짜별 그래프) 
    main_rse_temp <- main_rse[m]
    #RSE_R은 필터한 전체  data 중 분석 RSE에 해당하는 것만 고르기 
    RSE_R_2 <- filter(data6_2,RSE_SECTN %in% main_rse_temp)
    #15분 열 추가 
    RSE_R_2$time_interval <- NA
   # RSE_R_2 <- merge.data.frame(RSE_R_2,time_interval,by=c("tg"))
    RSE_R_2$speed <- NA
    RSE_R_2$speed <- (RSE_R_2$dis)/as.double(RSE_R_2$time2/3600,units='secs') #km/h, dis는 km 단위니까 별도 계산 불필요, 원래   초단위를 시간단위로 맞춰줌, time2는 초단위 
    
    #히스토그램 그리기
    #c <- hist(RSE_R$speed, main=main_rse[m], xlab="km/h", col="#80fd3d", breaks=seq(0, 100, 5))
    speed_all <- NA
    group_a <- data.frame(group = "20191203", value = RSE_R_1$speed)
    group_b <- data.frame(group = "20191204", value = RSE_R_2$speed)
    
    speed_all <- rbind(group_a,group_b) #두열 합치기

    
    a<-ggplot(speed_all, aes(x=group, y=value)) + geom_boxplot() + stat_summary(fun.y="mean", geom="point", shape=22, size=2, fill="blue") + xlab("Day") + ylab("Speed(km/h)") + scale_y_continuous(limits = c(0, 80)) + stat_summary(geom = "text", fun.y = "mean", position = position_nudge(x = 0.15), aes(label=sprintf("%.0f", ..y..)), size = 3) + stat_summary(geom = "text", fun.y = quantile, position = position_nudge(x = 0.48),aes(label=sprintf("%.0f", ..y..)), size = 3)  + ggtitle(main_rse_temp) + theme(plot.title = element_text(hjust = 0.5)) 
    a+theme(plot.title = element_text(color="black", size=8))
    ggsave(a, file=paste("boxplot", main_rse_temp ,".jpeg", sep="")) 
    
#    ggplot(data=RSE_R, aes(x = speed), xlab="km/h", col="#80fd3d") + geom_histogram(binwidth=5, fill="green", colour="black") + ggtitle(main_rse_temp) +
#      theme(plot.title = element_text(hjust = 0.5)) + xlab("Speed(km/h)") + ylab("Count") + scale_x_continuous(limits = c(0, 100))
#    ggsave(file=paste(main_rse_temp,"_",naljja,"_histogram2",".jpeg", sep="")) 
  }


