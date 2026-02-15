a <- c(1:3)
y <- c(1,2,3,NA)
z<- 3*y

# 145p
x<-c(1,10,20)
y<-c("?‚¬ê³?","ë°?","ë³µìˆ­?•„")
xy<-c(x,y)
xy

# 146p
m<-matrix(c(1,2,3,4,5,6),ncol=2)
m

dimnames(A)<-list(c("t1","t2","t3"),c("a1","a2","a3"))
A

#147p
m<-matrix(c(1,2,3,4,5,6),ncol=2)
r1<-c(10,10)
rbind(m,r1)

# 147p 
a1<-c(100,200,300)
b1<-c("a","b","c")
c1<-c(FALSE,FALSE,FALSE)
d1 <- c(1,1,1)
D<-data.frame(income=a1,car=b1,marriage=c1)
D
cbind(D,d1)
cbind(d1,D)

#148p
array(1:12,dim = c(3,4))
x<-array(1:12,dim=c(2,2,3))
x

#148p
x<-list(name="kimDoHyune",height=182)
x

#150p
rep(1,3)
rep(2:5,3)
seq(1,3)
seq(1,11,by=2)
seq(1,11,length=7)

#150p
a<-1:10
a
a+a
a-a
a/a
a<-c(2,7,3)
a
t(a)
z<-a%*%t(a)
z

#151p
A<-matrix(c(23,41,12,35,67,1,24,7,53),nrow=3)
A
5*A
solve(A)

#152p
c<-1:10
mean(c)
var(c)
sd(c)

#152p
sum(c)
median(c)
log(c)
a<-1:10
b<-log(c)
cov(a,b)
cor(a,b)
summary(a)

#153p
b<-c("a","b","c")
b

b[2]
b[-3]
b[c(1,2)]

#153p
#1) for
a<-c()
for(i in 1:9)
{a[i]=i*i
}
a
#2)while
x=1
while(x<5) {
  x=x+1
  print(x)
}
#3)if~else
gender<-c("m","f","m","f","m")
gender<-ifelse(gender=="f",0,1)
gender

#154p
foruse<-function(a){ 
  isum<-0  
  for(i in 1:a){ 
    isum=isum+i 
  }
  print(isum) 
}
foruse(3)  

#155p
#1)
  number<-1:5
  alphabet<-c("a","b","c")
  paste(number,alphabet)
  paste(number,alphabet,sep="to the")
#2)
  country<-c("korea","Japan")
  substr(country,1,2)
#3)
  as.integer(3.14)
  as.numeric("foo")
  as.numeric(FALSE)
  as.logical(0.45)
#4)
  as.Date("2018-01-13")
  as.Date("01/13/2018",format="%m/%d/%Y")
  format(Sys.Date())
  format(Sys.Date(),format="%m/%d/%Y")
  
  format(Sys.Date(),'%a')
  format(Sys.Date(),'%b')
  format(Sys.Date(),'%y')
  format(Sys.Date(),'%Y')
  
#157p
  math<-c(95,65,80,92,60,75,88,100,75,68)
  scie<-c(90,70,80,95,65,70,85,95,70,60)
  plot(math,scie)
#157p
  pairs(iris[1:4], main = "Anderson???s Iris Data -- 3 species",
        pch=21, bg = c("red", "green3", "blue")[unclass(iris$Species)])
  
#158p
  height<-c(182,160,165,170,163,160,181,166,159,145,175)
  hist(height)
  boxplot(height)
  

#160p
  install.packages("reshape2")
  library(reshape2)
  install.packages("reshape")
  library(reshape)
  data(airquality)
  names(airquality)<-tolower(names(airquality))
  names(airquality)
  T<-melt(airquality,id=c("month","day"),na.rm=TRUE)
  T
#161p
  cast(T,day~month~variable)
  b<-acast(T,month~variable,mean)
  b
  d<-cast(T,month~variable,mean,margins = c("grand_row","grand_col"))
  d
  e<-cast(T,day~month,mean,subset=variable=="ozone")
  e
  f<-cast(T,month~variable,range)
  f
  
#162p
  install.packages("sqldf")
  library(sqldf)
  data(iris)
  sqldf("select*from iris")
  sqldf("select*from iris limit 10")
  sqldf("select count(*) from iris where Species like 'se%'")

#163p
  set.seed(1)
  d<-data.frame(year=rep(2012:2014,each=6),count=round(runif(9,0,20)))
  d
  install.packages("plyr")
  library(plyr)
  
  
  ddply(d,"year",function(x){
    mean.count=mean(x$count)
    sd.count=sd(x$count)
    cv=sd.count/mean.count
    data.frame(cv.count=cv)
  })
  
  ddply(d,.(year),summarise,mean.count=mean(count))
  ddply(d,.(year),transform,total.count=sum(count))
  
#164p
  install.packages("data.table")
  library(data.table)
  DT<-data.table(x=c("b","b","b","a","a"),v=rnorm(5))
  DT
  str(cars)
  CARS<-as.data.table(cars)
  head(CARS)
  tables()
#165p  
  sapply(CARS,class)
  DT
  setkey(DT,x)
  
  tables()
  DT["b"]
  DT['b',mult="first"]
  DT['b',mult="last"]
  
#167p
  data(iris)
  head(iris)
  str(iris)
  summary(iris)
  cov(iris[,1:4])
  cor(iris[,1:4])
  
#168p 
  y<-c(1,2,3,NA)
  is.na(y)
  
  data(iris)
  iris[iris$Petal.Width==0.2,"Petal.Width"]<-NA
  is.na(iris$Petal.Width)
  

  x<-c(1,2,NA,3)
  mean(x)
  mean(x,na.rm=TRUE)
  


  install.packages("reshape")
  library(reshape)
  data(french_fries)
  # ê²°ì¸¡?–‰ë§? ì¶”ì¶œ
  french_fries[!complete.cases(french_fries),]
  # ê²°ì¸¡ê°’ì´ ?—†?Š” ?–‰ë§? ì¶”ì¶”
  french_fries[complete.cases(french_fries),]
  
#169p
  install.packages("Amelia")
  library(Amelia)
  data(freetrade)
  head(freetrade)
  a.out<-amelia(freetrade,m=5,ts="year",cs="country")
  hist(a.out$imputations[[3]]$tariff, col="grey", border="white")

  missmap(a.out) 
  freetrade$tariff<-a.out$imputations[[5]]$tariff 
  missmap(freetrade)
  
#171p 
install.packages("outliers")
library(outliers)
set.seed(1234)
y=rnorm(100)
outlier(y)
outlier(y,opposite = TRUE)
dim(y)<-c(20,5)
outlier(y)
outlier(y,opposite =TRUE)
boxplot(y)


#179p ?˜ˆ? œ 01
data(iris)
head(iris)
mean(iris$Sepal.Length)

#181p ?˜ˆ? œ 02

set.seed(2)
x=runif(10,0,11) 
y=2+3*x+rnorm(10,0,0.2)
dfrm<-data.frame(x,y)
dfrm
lm(y~x,data=dfrm)

#182p ?˜ˆ? œ 03
set.seed(2)
u<-runif(10,0,11)
v<-runif(10,11,20)
w<-runif(10,1,30)
y=3+0.1*u+2*v-3*w+rnorm(10,0,0.1)
dfrm1<-data.frame(y,u,v,w)
dfrm1
m<-lm(y~u+v+w,dfrm1)
m
summary(m)
options(scipen=999)
#183p ?˜ˆ? œ 04
install.packages("MASS")
library(MASS)
data("ChickWeight")
chick<-ChickWeight[ChickWeight$Diet==1,]
chick<-ChickWeight[ChickWeight$Chick==1,]
chick


lm(weight~Time,chick)
m1<-lm(weight~Time,chick)
summary(m1)

#185p ?˜ˆ? œ 05
data(cars)
m<-lm(dist~speed,cars)
summary(m)
par(mfrow=c(2,2))
plot(m)
par(mfrow=c(1,1))
#189p ?˜ˆ? œ 06
x1<-c(7,1,11,11,7,11,3,1,2,21,1,11,10)
x2<-c(26,29,56,31,52,55,71,31,54,47,40,66,68)
x3<-c(6,15,8,8,6,9,17,22,18,4,23,9,8) 
x4<-c(60,52,20,47,33,22,6,44,22,26,34,12,12)
y<-c(78.5,74.3,104.3,87.6,95.9,109.2,102.7,72.5,93.1,115.9,83.8,113.3,109.4)
df<-data.frame(x1,x2,x3,x4,y)
head(df)

#190p
a<-lm(y~x1+x2+x3+x4,data=df)
a
#190p
summary(a)

#190p 
a<-lm(y~x1+x2+x4,data=df)
a
summary(a)

#191p 
a<-lm(y~x1+x2,data=df)
a
summary(a)

#192p ?˜ˆ? œ 07
step(lm(y~1,df),scope=list(lower=~1,upper=~x1+x2+x3+x4),direction="forward")

#197p ?ƒê´€ê³„ìˆ˜
cor.test(c(1,2,3,4,5),c(1,0,5,7,9),method="pearson")

#198p ?˜ˆ? œ 08

loc<-cmdscale(eurodist)
loc
x<-loc[,1]
y<-loc[,2]
plot(x,y,type="n",main="eurodist")
text(x,y,rownames(loc),cex=.8,col="red")
abline(v=0,h=0)


#200p ?˜ˆ? œ 09
install.packages("datasets")
library(datasets)
data("USArrests")
head(USArrests)
fit<-prcomp(USArrests,scale=TRUE)# scale=TRUE ?‘œì¤€?™” 
summary(fit)
fit$rotation
plot(fit,type="lines")
biplot(fit)


#207p ?˜ˆ? œ 10
Nile
plot(Nile)

#208p
Nile.diff1<-diff(Nile,differences = 1)
plot(Nile.diff1)
Nile.diff2<-diff(Nile,differences = 2)
plot(Nile.diff2)
plot(ldeaths)

#209p ?˜ˆ? œ 11
ldeaths
plot(ldeaths)
ldeaths.decompose<-decompose(ldeaths)
ldeaths.decompose$seasonal 
ldeaths.decompose.adj<-ldeaths-ldeaths.decompose$seasonal
plot(ldeaths.decompose.adj)

#211p ?˜ˆ? œ 12
acf(Nile.diff2,lag.max=20)
acf(Nile.diff2,lag.max=20,plot=FALSE)
pacf(Nile.diff2,lag.max=20)
pacf(Nile.diff2,lag.max=20,plot=FALSE)

#213p
install.packages("forecast")
library(forecast)

auto.arima(Nile)
Nile.arima<-arima(Nile,order=c(1,1,1))
Nile.arima
Nile.forecast<-forecast(Nile.arima,h=50)
Nile.forecast
plot(Nile.forecast)

#219p ?˜ˆ? œ 13
x<-c(27.2,27.7,28.3,28.4,29.9)
male<-c(2,17,26,19,27)
female<-c(25,7,4,8,1)
total=male+female
pmale<-male/total
z<-lm(pmale~x)
summary(z)
p<-coefficients(z)[1]+coefficients(z)[2]*x
p

#219p ?˜ˆ? œ 14
logit<-log(pmale/(1-pmale))
z1<-lm(logit~x)
summary(z1)

#220p
logit2<-coefficients(z1)[1]+coefficients(z1)[2]*x
rmalehat<-exp(logit2)/(1+exp(logit2))
rmalehat

#220p ?˜ˆ? œ 15
logit<-glm(pmale~x,family = "binomial",weights = total)
summary(logit)
exp(-61.3183)*exp(2.2111*27)
exp(-61.3183)*exp(2.2111*28)

#221p ?˜ˆ? œ 16
colnames(iris)<-tolower(colnames(iris))
a<-subset(iris,species=="setosa"|species=="versicolor")
a$species<-factor(a$species)

#222p
b<-glm(species~sepal.length,data=a,family = binomial)
summary(b)
coef(b)
#223p
fitted(b)[c(1:3,98:100)]
predict(b,newdata = a[c(1,50,51,100),],type="response")

cdplot(species~sepal.length,data=a)


#224p 
attach(mtcars)
str(mtcars)

#224p ?˜ˆ? œ 17
glm.vs<-glm(vs~mpg+am,data=mtcars,family="binomial")
summary(glm.vs)

#225p ?˜ˆ? œ 18
anova(glm.vs,test="Chisq")

#225p ?˜ˆ? œ 19
install.packages("pscl")
library(pscl)
pR2(glm.vs)

#228p ?˜ˆ? œ 20
colnames(iris)<-tolower(colnames(iris))
install.packages("nnet")
library(nnet)
data<-iris
scale<-data.frame(lapply(data[,1:4], function(x) scale(x)))
scale$species<-data$species
index<-sample(1:nrow(scale),round(0.75*nrow(scale)),replace=FALSE)
train<-scale[index,]
test<-scale[-index,]
model<-nnet(species~.,size=2,decay=5e-04,data=train)
summary(model)
predict.model<-predict(model,test[,1:4],type="class")
predict.model
actual<-test$species
confusion.matrix<-table(actual,predict.model)
confusion.matrix
sum(predict.model==actual)/NROW(predict.model)

#233p ?˜ˆ? œ 21
colnames(iris)<-tolower(colnames(iris))
install.packages("rpart")
library(rpart)
k<-rpart(species~.,data=iris)
k
plot(k,compress=T,margin=.3)
text(k,cex=1.0)
#234p 
install.packages("rpart.plot")
library(rpart.plot)
prp(k,type=4,extra=2,digits = 3)

#235p
head(predict(k,newdata=iris,type="class"))
printcp(k)
plotcp(k)
install.packages("caret")
library(caret)
install.packages("e1071")
library(e1071)
rpartpred<-predict(k,iris,type="class")
confusionMatrix(rpartpred,iris$species)

#237p ?˜ˆ? œ 22
install.packages("adabag")
library(adabag)
data(iris)
set.seed(1)
train<-c(sample(1:50,25), sample(51:100,25), sample(101:150,25)) 
iris.bagging<-bagging(Species~., data=iris[train, ], mfinal=10,control 
= rpart.control(maxdepth=1))
iris.bagging
iris.bagging$importance
barplot(iris.bagging$importance[order(iris.bagging$importance,
decreasing = TRUE)],ylim=c(0, 100),main = "Variables Relative Importance", col= "red")
table(iris.bagging$class, iris$Species[train], dnn = c("Predicted Class", "Observed Class"))
1 - sum(iris.bagging$class == iris$Species[train]) /length(iris$Species[train])
iris.predbagging <- predict.bagging(iris.bagging, newdata = iris[train, ])
iris.predbagging

#239p ?˜ˆ? œ 23
library(adabag)
set.seed(1)
data(iris)
names(iris)<-tolower(names(iris))
train<-c(sample(1:50,25),sample(51:100,25),sample(101:150,25))
iris.adaboost<-boosting(species~.,data=iris[train,],mfinal=10,control
=rpart.control(maxdepth=1))
iris.adaboost
iris.adaboost$importance
iris.adaboost$weights
barplot(iris.adaboost$importance[order(iris.adaboost$importance,
decreasing=TRUE)],ylim=c(0,100),main="Variables RelativeImportance",col="red")
table(iris.adaboost$class,iris$species[train],dnn=c("Predicted Class","Observed Class"))




#241p ?˜ˆ? œ 24
install.packages("randomForest")
library(randomForest)
library(rpart)
data(stagec)
stagec3<-stagec[complete.cases(stagec),]
head(stagec3)
set.seed(1234)
ind<-sample(2,nrow(stagec3),replace=TRUE,prob=c(0.7,0.3))
train<-stagec3[ind==1,]
test<-stagec3[ind==2,]
rf<-randomForest(ploidy~.,data=train,ntree=100,proximity=TRUE,importance=TRUE)
table(predict(rf),train$ploidy) 
print(rf)
varImpPlot(rf)


#243p ?˜ˆ? œ 25
install.packages("e1071")
library(e1071)
names(iris)<-tolower(names(iris))
s<-sample(150,100)
col<-c("petal.length","petal.width","species") 
iris_train<-iris[s,col] 
iris_test<-iris[-s,col] 
iris_svm<-svm(species~.,data=iris_train,cost=1,kernel="linear")
plot(iris_svm,iris_train[,col])
p<-predict(iris_svm,iris_test[,col],type="class")
plot(p)
table(p,iris_test[,3])


#245p ?˜ˆ? œ 26
library(e1071)
data(iris)
colnames(iris)<-tolower(colnames(iris))
m<-naiveBayes(species~., data=iris)
m 
table(predict(m,iris[,-5],dnn=list('predicted','actual')))

#250p ?˜ˆ? œ 27
set.seed(1234)
str(infert)
infert<-infert[sample(nrow(infert)),]
infert<-infert[,c("age","parity","induced","spontaneous","case")]
traindata<-infert[1:(nrow(infert)*0.7),]
testdata<-infert[(nrow(infert)*0.7+1):nrow(infert),]
install.packages("neuralent")
library(neuralnet)
net.infert<-neuralnet(case~age+parity+induced+spontaneous,data=traindata
,hidden=3,err.fct="ce",linear.output=FALSE,likelihood=TRUE)
n_test<-subset(testdata,select =-case)
head(n_test)
nn_pred<-compute(net.infert,n_test) # model estimate value
testdata$net_pred<-nn_pred$net.result
head(testdata)

#251 p
install.packages("C50")
library(C50)
traindata$case<-factor(traindata$case)
#categorical variable for target
dt.infert<-C5.0(case~age+parity+induced+spontaneous,data=traindata)
testdata$dt_pred<-predict(dt.infert,testdata,type="prob")[,2]
head(testdata)
install.packages("Epi")
library(Epi)
neural_ROC<-ROC(form=case~net_pred,data=testdata,plot="ROC")
dtree_ROC<-ROC(form=case~dt_pred, data=testdata,plot="ROC")



#252p ?˜ˆ? œ 28
install.packages("ROCR")
library(ROCR)
n_r<-prediction(testdata$net_pred,testdata$case)
d_r<-prediction(testdata$dt_pred,testdata$case)
n_p<-performance(n_r,"tpr","fpr")
d_p<-performance(d_r,"tpr","fpr")
plot(n_p,col="red")
par(new=TRUE)
plot(d_p,col="blue")
abline(a=0,b=1)

#253p
n_lift<-performance(n_r,"lift","rpp")
plot(n_lift,col="red")
abline(v=0.2)

#262p ?˜ˆ? œ 29
install.packages("kohonen")
library(kohonen)
data("wines")
head(wines)
set.seed(7)
wine.som <- som(scale(wines), grid = somgrid(5, 4, "hexagonal")) 
summary(wine.som)
plot(wine.som,main="wine data") 

#263p ?˜ˆ? œ 30
par(mfrow=c(1,3)) 
plot(wine.som,type="counts")
plot(wine.som,type="quality")
plot(wine.som,type="mapping")

