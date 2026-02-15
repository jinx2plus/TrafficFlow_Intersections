pacman::p_load('factoextra','gmapsdistance','manipulate','mosaic','tidyr','PerformanceAnalytics','writexl',
               'mgcv','mclust','fpc','NbClust','factoextra','kmed','cluster','ggdendro','corrplot','tidyverse',
               'foreach','psych','Metrics','dplyr','foreign','reshape','reshape2','data.table','Rcpp',
               'inline','RcppEigen','rbenchmark','RUnit','rstan','corrplot','scales','NbClust','descr','AER',
               'ggplot2','plyr','ineq','lmtest','plm','car','tseries','sandwich','gridExtra','systemfit',
               'directlabels','ggrepel','MASS','scales','fBasics','fst','Hmisc','generalhoslem','pgirmess',
               'aod','ResourceSelection','erer','AMR','grDevices','EnvStats','rlist','GGally','hrbrthemes',
               'plotly','stringr','olsrr','maptools','spdep','leaflet','RColorBrewer','spatialreg','dfidx',
               'spatstat','ggpmisc','readxl','beepr','writexl','tidygraph','ggraph','gtools','haven','VGAM','nnet','mlogit')
options(dplyr.summarise.inform = FALSE)
multiplot <- function(..., plotlist=NULL, file, cols=1, layout=NULL) {
  library(grid)
  
  # Make a list from the ... arguments and plotlist
  plots <- c(list(...), plotlist)
  
  numPlots = length(plots)
  
  # If layout is NULL, then use 'cols' to determine layout
  if (is.null(layout)) {
    # Make the panel
    # ncol: Number of columns of plots
    # nrow: Number of rows needed, calculated from # of cols
    layout <- matrix(seq(1, cols * ceiling(numPlots/cols)),
                     ncol = cols, nrow = ceiling(numPlots/cols))
  }
  
  if (numPlots==1) {
    print(plots[[1]])
    
  } else {
    # Set up the page
    grid.newpage()
    pushViewport(viewport(layout = grid.layout(nrow(layout), ncol(layout))))
    
    # Make each plot, in the correct location
    for (i in 1:numPlots) {
      # Get the i,j matrix positions of the regions that contain this subplot
      matchidx <- as.data.frame(which(layout == i, arr.ind = TRUE))
      
      print(plots[[i]], vp = viewport(layout.pos.row = matchidx$row,
                                      layout.pos.col = matchidx$col))
    }
  }
}
options("scipen" = 100)
setwd('D:/data/')

##################### 수도권 전체
getwd()
setwd("D:/연구원/일반사업/")

rawdt <- data.table(read_excel('D:/연구원/일반사업/rawdata.xlsx', sheet=1))
rawdt[,date:=as.factor(date)]
rawdt[,users:=users/10000] #단위: 만명
rawdt[,year:=as.character(year)]

rawdt[,date2:=format(as.Date(date2, "%Y-%m-%d"), "%Y-%m")]

dt <- rawdt %>% group_by(date, date2, year, month) %>% summarise(users=sum(users)) %>% data.table()
dt19 <- dt[year==2019,.(year, date2, users)]
dt20 <- dt[year==2020,.(year, date2, users)]
dt21 <- dt[year==2021,.(year, date2, users)]
dt[,diff:=(users-dplyr::lag(users))/users*100]
dt[,chg:=(users-dplyr::lag(users))]

p <- ggplot(dt, aes(x=month, y=users, fill=year))+
  geom_bar(position='dodge',stat='identity',width=0.7, alpha=0.7)+
  scale_y_continuous(labels=comma)+ylab('승차자수(만명)')+
  theme(legend.position='bottom',axis.title.x=element_blank(), axis.text=element_text(size=15),
        axis.title=element_text(size=15), legend.title=element_blank(), legend.text=element_text(size=15))
ggsave(p, file='D:/연구원/일반사업/분석결과/수도권_막대.tiff', width=14, height=8)

p <- ggplot(dt, aes(x=date2, y=users, group=1))+
  geom_point(alpha=0.7)+geom_smooth(method='loess')+
  scale_y_continuous(labels=comma)+ylab('승차자수(만명)')+
  theme(legend.position='bottom',axis.title.x=element_blank(), axis.text=element_text(size=15),
        axis.text.x=element_text(angle = 90, vjust = 0.5, hjust=1, size=10),
        axis.title=element_text(size=15), legend.title=element_blank(), legend.text=element_text(size=15))
ggsave(p, file='D:/연구원/일반사업/분석결과/수도권_추세.tiff', width=14, height=8)

p <- ggplot(dt[!is.na(diff),], aes(x=date, y=diff, group=1))+
  geom_point(alpha=0.7)+geom_smooth(method='loess')+
  scale_y_continuous(labels=comma)+ylab('전월대비 변화율(%)')+
  theme(legend.position='bottom',axis.title.x=element_blank(), axis.text=element_text(size=15),
        axis.text.x=element_text(angle = 90, vjust = 0.5, hjust=1, size=10),
        axis.title=element_text(size=15), legend.title=element_blank(), legend.text=element_text(size=15))
ggsave(p, file='D:/연구원/일반사업/분석결과/수도권_변화율.tiff', width=14, height=8)

p <- ggplot(dt[!is.na(chg),], aes(x=date, y=chg, group=1))+
  geom_point(alpha=0.7)+geom_smooth(method='loess')+
  scale_y_continuous(labels=comma)+ylab('전월대비 변화량(만명)')+
  theme(legend.position='bottom',axis.title.x=element_blank(), axis.text=element_text(size=15),
        axis.text.x=element_text(angle = 90, vjust = 0.5, hjust=1, size=10),
        axis.title=element_text(size=15), legend.title=element_blank(), legend.text=element_text(size=15))
ggsave(p, file='D:/연구원/일반사업/분석결과/수도권_변화량.tiff', width=14, height=8)

dt_year <- cbind(dt19[,.(date2, users)], dt20[,.(users)], dt21[,.(users)])
colnames(dt_year) <- c('month','u.19','u.20','u.21')
dt_year[,month:=1:12]
dt_year[,month:=paste(month,'월',sep='')]
dt_year[,month:=factor(month, levels=c('1월','2월','3월','4월','5월','6월','7월','8월','9월','10월','11월','12월'))]
dt_year[,chg1920:=(u.20-u.19)/u.19*100]
dt_year[,chg2021:=(u.21-u.20)/u.20*100]
dt_year[,chg1921:=(u.21-u.19)/u.19*100]

dt_diff <- data.table(melt(dt_year[,.(month, u.19, u.20, u.21)], id.vars='month', variable.name='year',value.name='users'))
dt_diff[,year:=ifelse(year=='u.19', 2019,
                      ifelse(year=='u.20', 2020, 2021))]
dt_diff[,year:=as.character(year)]
dt_chg <- data.table(melt(dt_year[,.(month, chg1920, chg1921, chg2021)], id.vars='month', variable.name='year',value.name='users'))
dt_chg[,year:=ifelse(year=='chg1920', '2019년 대비 2020년',
                      ifelse(year=='chg1921', '2019년 대비 2021년', '2020년 대비 2021년'))]

p <- ggplot(dt_diff, aes(x=month, y=users, group=year, col=year, fill=year))+
  geom_point(size=3)+geom_line()+
  scale_y_continuous(labels=comma)+ylab('승차자수(만명)')+
  theme(legend.position='bottom',axis.title.x=element_blank(), axis.text=element_text(size=15),
        axis.text.x=element_text(angle = 90, vjust = 0.5, hjust=1, size=15),
        axis.title=element_text(size=15), legend.title=element_blank(), legend.text=element_text(size=15))
ggsave(p, file='D:/연구원/일반사업/분석결과/수도권_승차자수_연도별.tiff', width=14, height=8)

p <- ggplot(dt_chg, aes(x=month, y=users, group=year, col=year, fill=year))+
  geom_point(size=3)+geom_line()+
  geom_hline(yintercept=0, linetype='dashed', color='red', size=1)+
  scale_y_continuous(labels=comma)+ylab('변화율(%)')+
  theme(legend.position='bottom',axis.title.x=element_blank(), axis.text=element_text(size=15),
        axis.text.x=element_text(angle = 90, vjust = 0.5, hjust=1, size=15),
        axis.title=element_text(size=15), legend.title=element_blank(), legend.text=element_text(size=15))
ggsave(p, file='D:/연구원/일반사업/분석결과/수도권_승차자수_연도별_차이.tiff', width=14, height=8)


##################### 수도권 기관별
getwd()
setwd("D:/연구원/일반사업/")

rawdt <- data.table(read_excel('D:/연구원/일반사업/rawdata.xlsx', sheet=1))
rawdt[,date:=as.factor(date)]
rawdt[,users:=users/10000] #단위: 만명
rawdt[,year:=as.character(year)]

rawdt[,date2:=format(as.Date(date2, "%Y-%m-%d"), "%Y-%m")]

dt <- rawdt %>% group_by(city, date2, year, month) %>% summarise(users=sum(users)) %>% data.table()
dt19 <- dt[year==2019,.(year, city, date2, users)]
dt20 <- dt[year==2020,.(year, city, date2, users)]
dt21 <- dt[year==2021,.(year, city, date2, users)]

p <- ggplot(dt, aes(x=date2, y=users, col=city, fill=city, group=city))+
  geom_point(alpha=0.7)+geom_line()+
  scale_y_continuous(labels=comma)+ylab('승차자수(만명)')+
  facet_wrap(~city, scale='free', ncol=1)+
  theme(legend.position='bottom',axis.title.x=element_blank(), axis.text=element_text(size=15),
        axis.text.x=element_text(angle = 90, vjust = 0.5, hjust=1, size=10),
        axis.title=element_text(size=15), legend.title=element_blank(), legend.text=element_text(size=15),
        strip.text.x = element_text(size = 15))
ggsave(p, file='D:/연구원/일반사업/분석결과/수도권_추세_기관별.tiff', width=14, height=8)

dt_year <- cbind(dt19[,.(date2, city, users)], dt20[,.(users)], dt21[,.(users)])
colnames(dt_year) <- c('month','city','u.19','u.20','u.21')
dt_year[,month:=as.numeric(substr(month, 6, 7))]
dt_year[,month:=paste(month,'월',sep='')]
dt_year[,month:=factor(month, levels=c('1월','2월','3월','4월','5월','6월','7월','8월','9월','10월','11월','12월'))]
dt_year[,chg1920:=(u.20-u.19)/u.19*100]
dt_year[,chg2021:=(u.21-u.20)/u.20*100]
dt_year[,chg1921:=(u.21-u.19)/u.19*100]

dt_diff <- data.table(melt(dt_year[,.(month, city, u.19, u.20, u.21)], id.vars=c('month','city'), variable.name='year',value.name='users'))
dt_diff[,year:=ifelse(year=='u.19', 2019,
                      ifelse(year=='u.20', 2020, 2021))]
dt_diff[,year:=as.character(year)]
dt_chg <- data.table(melt(dt_year[,.(month, city, chg1920, chg1921, chg2021)], id.vars=c('month', 'city'), variable.name='year',value.name='users'))
dt_chg[,year:=ifelse(year=='chg1920', '2019년 대비 2020년',
                     ifelse(year=='chg1921', '2019년 대비 2021년', '2020년 대비 2021년'))]

p <- ggplot(dt_diff, aes(x=month, y=users, group=year, col=year, fill=year))+
  geom_point(size=3)+geom_line()+
  scale_y_continuous(labels=comma)+ylab('승차자수(만명)')+
  facet_wrap(~city, scale='free', ncol=1)+
  theme(legend.position='bottom',axis.title.x=element_blank(), axis.text=element_text(size=15),
        axis.text.x=element_text(angle = 90, vjust = 0.5, hjust=1, size=10),
        axis.title=element_text(size=15), legend.title=element_blank(), legend.text=element_text(size=15),
        strip.text.x = element_text(size = 15))
ggsave(p, file='D:/연구원/일반사업/분석결과/수도권_기관별_승차자수_연도별.tiff', width=14, height=8)

p <- ggplot(dt_chg, aes(x=month, y=users, group=year, col=year, fill=year))+
  geom_point(size=3)+geom_line()+
  geom_hline(yintercept=0, linetype='dashed', color='red', size=1)+
  scale_y_continuous(labels=comma)+ylab('변화율(%)')+
  facet_wrap(~city, scale='free', ncol=1)+
  theme(legend.position='bottom',axis.title.x=element_blank(), axis.text=element_text(size=15),
        axis.text.x=element_text(angle = 90, vjust = 0.5, hjust=1, size=10),
        axis.title=element_text(size=15), legend.title=element_blank(), legend.text=element_text(size=15),
        strip.text.x = element_text(size = 15))
ggsave(p, file='D:/연구원/일반사업/분석결과/수도권_기관별_승차자수_연도별_차이.tiff', width=14, height=8)

###########

##################### 지방 전체
getwd()
setwd("D:/연구원/일반사업/")

rawdt <- data.table(read_excel('D:/연구원/일반사업/rawdata.xlsx', sheet=2))
rawdt[,date:=as.factor(date)]
rawdt[,users:=users/10000] #단위: 만명
rawdt[,year:=as.character(year)]

rawdt[,date2:=format(as.Date(date2, "%Y-%m-%d"), "%Y-%m")]

dt <- rawdt %>% group_by(date, date2, year, month) %>% summarise(users=sum(users)) %>% data.table()
dt19 <- dt[year==2019,.(year, date2, users)]
dt20 <- dt[year==2020,.(year, date2, users)]
dt21 <- dt[year==2021,.(year, date2, users)]
dt[,diff:=(users-dplyr::lag(users))/users*100]
dt[,chg:=(users-dplyr::lag(users))]

p <- ggplot(dt, aes(x=month, y=users, fill=year))+
  geom_bar(position='dodge',stat='identity',width=0.7, alpha=0.7)+
  scale_y_continuous(labels=comma)+ylab('승차자수(만명)')+
  theme(legend.position='bottom',axis.title.x=element_blank(), axis.text=element_text(size=15),
        axis.title=element_text(size=15), legend.title=element_blank(), legend.text=element_text(size=15))
ggsave(p, file='D:/연구원/일반사업/분석결과/지방_막대.tiff', width=14, height=8)

p <- ggplot(dt, aes(x=date2, y=users, group=1))+
  geom_point(alpha=0.7)+geom_smooth(method='loess')+
  scale_y_continuous(labels=comma)+ylab('승차자수(만명)')+
  theme(legend.position='bottom',axis.title.x=element_blank(), axis.text=element_text(size=15),
        axis.text.x=element_text(angle = 90, vjust = 0.5, hjust=1, size=10),
        axis.title=element_text(size=15), legend.title=element_blank(), legend.text=element_text(size=15))
ggsave(p, file='D:/연구원/일반사업/분석결과/지방_추세.tiff', width=14, height=8)

# p <- ggplot(dt[!is.na(diff),], aes(x=date, y=diff, group=1))+
#   geom_point(alpha=0.7)+geom_smooth(method='loess')+
#   scale_y_continuous(labels=comma)+ylab('전월대비 변화율(%)')+
#   theme(legend.position='bottom',axis.title.x=element_blank(), axis.text=element_text(size=15),
#         axis.text.x=element_text(angle = 90, vjust = 0.5, hjust=1, size=10),
#         axis.title=element_text(size=15), legend.title=element_blank(), legend.text=element_text(size=15))
# ggsave(p, file='D:/연구원/일반사업/분석결과/지방_변화율.tiff', width=14, height=8)
# 
# p <- ggplot(dt[!is.na(chg),], aes(x=date, y=chg, group=1))+
#   geom_point(alpha=0.7)+geom_smooth(method='loess')+
#   scale_y_continuous(labels=comma)+ylab('전월대비 변화량(만명)')+
#   theme(legend.position='bottom',axis.title.x=element_blank(), axis.text=element_text(size=15),
#         axis.text.x=element_text(angle = 90, vjust = 0.5, hjust=1, size=10),
#         axis.title=element_text(size=15), legend.title=element_blank(), legend.text=element_text(size=15))
# ggsave(p, file='D:/연구원/일반사업/분석결과/지방_변화량.tiff', width=14, height=8)

dt_year <- cbind(dt19[,.(date2, users)], dt20[,.(users)], dt21[,.(users)])
colnames(dt_year) <- c('month','u.19','u.20','u.21')
dt_year[,month:=1:12]
dt_year[,month:=paste(month,'월',sep='')]
dt_year[,month:=factor(month, levels=c('1월','2월','3월','4월','5월','6월','7월','8월','9월','10월','11월','12월'))]
dt_year[,chg1920:=(u.20-u.19)/u.19*100]
dt_year[,chg2021:=(u.21-u.20)/u.20*100]
dt_year[,chg1921:=(u.21-u.19)/u.19*100]

dt_diff <- data.table(melt(dt_year[,.(month, u.19, u.20, u.21)], id.vars='month', variable.name='year',value.name='users'))
dt_diff[,year:=ifelse(year=='u.19', 2019,
                      ifelse(year=='u.20', 2020, 2021))]
dt_diff[,year:=as.character(year)]
dt_chg <- data.table(melt(dt_year[,.(month, chg1920, chg1921, chg2021)], id.vars='month', variable.name='year',value.name='users'))
dt_chg[,year:=ifelse(year=='chg1920', '2019년 대비 2020년',
                     ifelse(year=='chg1921', '2019년 대비 2021년', '2020년 대비 2021년'))]

p <- ggplot(dt_diff, aes(x=month, y=users, group=year, col=year, fill=year))+
  geom_point(size=3)+geom_line()+
  scale_y_continuous(labels=comma)+ylab('승차자수(만명)')+
  theme(legend.position='bottom',axis.title.x=element_blank(), axis.text=element_text(size=15),
        axis.text.x=element_text(angle = 90, vjust = 0.5, hjust=1, size=15),
        axis.title=element_text(size=15), legend.title=element_blank(), legend.text=element_text(size=15))
ggsave(p, file='D:/연구원/일반사업/분석결과/지방_승차자수_연도별.tiff', width=14, height=8)

p <- ggplot(dt_chg, aes(x=month, y=users, group=year, col=year, fill=year))+
  geom_point(size=3)+geom_line()+
  geom_hline(yintercept=0, linetype='dashed', color='red', size=1)+
  scale_y_continuous(labels=comma)+ylab('변화율(%)')+
  theme(legend.position='bottom',axis.title.x=element_blank(), axis.text=element_text(size=15),
        axis.text.x=element_text(angle = 90, vjust = 0.5, hjust=1, size=15),
        axis.title=element_text(size=15), legend.title=element_blank(), legend.text=element_text(size=15))
ggsave(p, file='D:/연구원/일반사업/분석결과/지방_승차자수_연도별_차이.tiff', width=14, height=8)


##################### 지방 기관별
getwd()
setwd("D:/연구원/일반사업/")

rawdt <- data.table(read_excel('D:/연구원/일반사업/rawdata.xlsx', sheet=2))
rawdt[,date:=as.factor(date)]
rawdt[,users:=users/10000] #단위: 만명
rawdt[,year:=as.character(year)]

rawdt[,date2:=format(as.Date(date2, "%Y-%m-%d"), "%Y-%m")]

dt <- rawdt %>% group_by(city, date2, year, month) %>% summarise(users=sum(users)) %>% data.table()
dt19 <- dt[year==2019,.(year, city, date2, users)]
dt20 <- dt[year==2020,.(year, city, date2, users)]
dt21 <- dt[year==2021,.(year, city, date2, users)]

p <- ggplot(dt, aes(x=date2, y=users, col=city, fill=city, group=city))+
  geom_point(alpha=0.7)+geom_line()+
  scale_y_continuous(labels=comma)+ylab('승차자수(만명)')+
  facet_wrap(~city, scale='free', ncol=1)+
  theme(legend.position='bottom',axis.title.x=element_blank(), axis.text=element_text(size=15),
        axis.text.x=element_text(angle = 90, vjust = 0.5, hjust=1, size=10),
        axis.title=element_text(size=15), legend.title=element_blank(), legend.text=element_text(size=15),
        strip.text.x = element_text(size = 15))
ggsave(p, file='D:/연구원/일반사업/분석결과/지방_추세_기관별.tiff', width=14, height=8)

dt_year <- cbind(dt19[,.(date2, city, users)], dt20[,.(users)], dt21[,.(users)])
colnames(dt_year) <- c('month','city','u.19','u.20','u.21')
dt_year[,month:=as.numeric(substr(month, 6, 7))]
dt_year[,month:=paste(month,'월',sep='')]
dt_year[,month:=factor(month, levels=c('1월','2월','3월','4월','5월','6월','7월','8월','9월','10월','11월','12월'))]
dt_year[,chg1920:=(u.20-u.19)/u.19*100]
dt_year[,chg2021:=(u.21-u.20)/u.20*100]
dt_year[,chg1921:=(u.21-u.19)/u.19*100]

dt_diff <- data.table(melt(dt_year[,.(month, city, u.19, u.20, u.21)], id.vars=c('month','city'), variable.name='year',value.name='users'))
dt_diff[,year:=ifelse(year=='u.19', 2019,
                      ifelse(year=='u.20', 2020, 2021))]
dt_diff[,year:=as.character(year)]
dt_chg <- data.table(melt(dt_year[,.(month, city, chg1920, chg1921, chg2021)], id.vars=c('month', 'city'), variable.name='year',value.name='users'))
dt_chg[,year:=ifelse(year=='chg1920', '2019년 대비 2020년',
                     ifelse(year=='chg1921', '2019년 대비 2021년', '2020년 대비 2021년'))]

p <- ggplot(dt_diff, aes(x=month, y=users, group=year, col=year, fill=year))+
  geom_point(size=3)+geom_line()+
  scale_y_continuous(labels=comma)+ylab('승차자수(만명)')+
  facet_wrap(~city, scale='free', ncol=1)+
  theme(legend.position='bottom',axis.title.x=element_blank(), axis.text=element_text(size=15),
        axis.text.x=element_text(angle = 90, vjust = 0.5, hjust=1, size=10),
        axis.title=element_text(size=15), legend.title=element_blank(), legend.text=element_text(size=15),
        strip.text.x = element_text(size = 15))
ggsave(p, file='D:/연구원/일반사업/분석결과/지방_기관별_승차자수_연도별.tiff', width=14, height=8)

p <- ggplot(dt_chg, aes(x=month, y=users, group=year, col=year, fill=year))+
  geom_point(size=3)+geom_line()+
  geom_hline(yintercept=0, linetype='dashed', color='red', size=1)+
  scale_y_continuous(labels=comma)+ylab('변화율(%)')+
  facet_wrap(~city, scale='free', ncol=1)+
  theme(legend.position='bottom',axis.title.x=element_blank(), axis.text=element_text(size=15),
        axis.text.x=element_text(angle = 90, vjust = 0.5, hjust=1, size=10),
        axis.title=element_text(size=15), legend.title=element_blank(), legend.text=element_text(size=15),
        strip.text.x = element_text(size = 15))
ggsave(p, file='D:/연구원/일반사업/분석결과/지방_기관별_승차자수_연도별_차이.tiff', width=14, height=8)

