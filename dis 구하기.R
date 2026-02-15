setwd("C:/Users/YJP/Documents/2019 박용진/1. 자료분석/2. data 분석 #2")

RSE_SECTN <- read.csv('대전RSE분석대상지20190514.csv')
RSE_bierror <- read.csv('RSE_SECTN2.csv')

RSE_SECTN2$RSE_SECTN <- paste(RSE_SECTN2$Start,RSE_SECTN2$End) #두행을 합쳐 하나의 행 추가
write.csv(RSE_SECTN2 , "RSE_SECTN2.csv")

data3 <- merge.data.frame(RSE_SECTN2,bierror,by=c("RSE_SECTN"))

RSE_bierror2 <- NULL

for (i in 1:nrow(RSE_bierror))    { 
    if (RSE_bierror$RSE_SECTN[i] = RSE_bierror$RSE_SECTN[j]) {
    RSE_bierror$distance.m.[i] <- RSE_SECTN$distance.m.
    }
  }

#위에꺼 다 되면 unique도 실행해서 중복되는 것 제거 해야함 
