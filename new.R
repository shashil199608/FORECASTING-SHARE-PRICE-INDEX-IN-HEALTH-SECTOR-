library(forecast)
library(lmtest)
library(FitAR)
library(tseries)
attach(data)
library(rugarch)
library(e1071)
library(FinTS)
library(zoo)
library(fGarch)
data=read.csv(file.choose(),header = TRUE)
data
as.numeric(data)
####data1<-read.table(file="clipboard",sep="\t",header=TRUE)
####data1
x<-ts(data[,2],start=c(2002,3),end=c(2018,9),frequency=12)
length(x)
##attributes(data)
plot(x,main='Time series plot of monthly market price indices',xlab='Time',ylab='Market indices')
acf(x,main='ACF for the original data')
pacf(x,main='PACF for the original data')
tsdisplay(x,type="partial",points=TRUE,xlab='Time',ylab='Market indices')
ndiffs(x)
nsdiffs(x)


########### fit the ARIMA model ######## 

fit1=Arima(x,order=c(0,0,0),seasonal= list(order = c(1, 0, 1), period = 12),lambda=0)
fit1
(1-pnorm(abs(fit1$coef)/sqrt(diag(fit1$var.coef))))*2
coeftest(fit1)
accuracy(fit1)
mymodel<-auto.arima(x)
mymodel

 
###Log transformation
x1<-log(x)
plot(x1,ylab='log(monthly indices)',xlab='Time')
acf(x,main='ACF for the log transformed data')
pacf(x,main='PACF for the log transformed data')
Box.test(x1, lag = 100, type="Ljung")
adf.test(x1,alternative="stationary")
kpss.test(x1)
nsdiffs(x1)
########### fit the ARIMA model ######## 
mymodel<-auto.arima(x1)
mymodel
fit1=Arima(x,order=c(0,0,1),seasonal= list(order = c(1, 0, 1), period = 12),include.constant=F,lambda=0)
fit1
(1-pnorm(abs(fit1$coef)/sqrt(diag(fit1$var.coef))))*2
coeftest(fit1)
accuracy(fit1)

####First differentiation

dx1<-diff(x1)
dx1
plot(dx1,xlab='Time',ylab='first difference of log(monthly indices)')
acf(dx1,main='ACF for the first differenced data')
pacf(dx1,main='PACF for the first differenced data')

Box.test (dx1, lag =48, type="Ljung")
adf.test(dx1,alternative="stationary")
nsdiffs(dx1)
kpss.test(dx1)
ArchTest(dx1,lags=12,demean=FALSE) 
mymodel<-auto.arima(dx1)
coefficients(mymodel)
summary(mymodel)
########### fit the ARIMA model ######## 

fit2=Arima(x,order=c(0,1,0),seasonal= list(order = c(1, 0, 0), period = 12),include.constant=F,lambda=0)
fit2
(1-pnorm(abs(fit2$coef)/sqrt(diag(fit2$var.coef))))*2
coeftest(fit2)
accuracy(fit2)

##########################second differenced data
dx2<-diff(dx1)
dx2

plot(dx2,xlab='Time',ylab='second difference of log(monthly indices)')
acf(dx2,main='ACF for the second differenced data')
pacf(dx2,main='PACF for the second differenced data')
Box.test(dx2, lag = 48, type="Ljung")
adf.test(dx2,alternative="stationary")
kpss.test(dx2)
ndiffs(dx2)
mymodel<-auto.arima(dx2)
mymodel
ArchTest(dx2,lags=10,demean=FALSE) 
#p-val=0.09>0.05,no arch effect
########### fit the ARIMA model ######## 
#acf.test<-acf(dx2,lag.max=1,ylim=c(-0.5,1))
#pacf.test<-pacf(dx2,lag.max=1,ylim=c(-0.5,1))
fit3=Arima(x,order=c(0,2,1),seasonal= list(order = c(1, 0, 1), period = 12),lambda=0)
fit3
summary(fit3)
coeftest(fit3)

(1-pnorm(abs(fit3$coef)/sqrt(diag(fit3$var.coef))))*2

accuracy(fit3)


for(i in 0 : 1){
  for(j in 0:3){
    for(k in 0:1){
      for(l in 0:1){
        
        fit=Arima(x,order=c(i,2,j),seasonal =list(order=c(k,0,l),period=12),lambda=0)
        fit.v=fitted(fit)
        AIC<-fit$aicc
        fit$coef
        fit$var.coef
        pval=(1-pnorm(abs(fit$coef)/sqrt(diag(fit$var.coef))))*2
        
        cat("the p value is ",i,"\n")
        cat("the q value is ",j,"\n")
        cat("the P value is ",k,"\n")
        cat("the Q value is ",l,"\n")
        cat("the AIC value is ",AIC,"\n")
        cat("the coefficients  ",coeff,"\n")
        cat("the p-values   ",pval,"\n")
        cat("\n")
      }
    }
  }
}
 
#######Forecasting 
myforecast<-forecast(fit3,level=95,h=6)
myforecast
attributes(myforecast)
 (myforecast$upper)
plot(myforecast,main="Forecasted values from ARIMA(0,2,1)(1,0,1)[12]")

xt<-ts(data[,2],start=c(2002,3),end=c(2019,3),frequency=12)
xt
fit.val<-fitted(fit3)
plot(myforecast)
plot(xt,main="Actual values and fitted values",xlab="time",ylab="price indices",ylim=c(100,1500),xlim=c(2002,2019),lty=1,col="blue",lwd=3)
lines(fit.val,col="red")
lines(ts(myforecast$mean,start=c(2018,10),frequency=12),lwd=2,col="red")
lines(ts(myforecast$lower[,2],start=c(2018,10),frequency=12),lwd=2,col="green")
lines(ts(myforecast$upper[,2],start=c(2018,10),frequency=12),lwd=2,col="green")
##############residuals
attributes(fit3)
R<-fit3$residuals
R
plot(R,main="Residuals of fitted model")
acf(R)
pacf(R)
#autocorrelations are zero
Box.test(R, lag = 120, type="Ljung")
#p-val<0.05,autocorrelation is not zero,whitenoise

ArchTest(R,lags=12,demean=FALSE)
#p-val>0.05,there is no ARCH effect


arch1<-garch(R,order=c(0,1),grad="numerical",trace=FALSE)
summary(arch1)
for(i in 1 : 10){
arch1<-garch(R,order=c(0,i),grad="numerical",trace=FALSE)
summary(arch1)
logLik(arch1)
AIC(arch1)
BIC(arch1)
cat("the arch term value is ",i,"\n")
cat("the LL value is ",logLik(arch1),"\n")
cat("the AIC value is ",AIC(arch1),"\n")
cat("the BIC value is ",BIC(arch1),"\n")
cat("\n")
}
#w=ugarchspec(variance.model=list(garchorder~c(2,1)),mean.model~list(armaorder=c(0,1)))
#w
#x_fit=ugarchfit(w,data=R,trace=FALSE)
#x_fit

#####################
 ArchTest(R,lags=12,demean=FALSE)
Box.test(sqr.residuals, lag = 12, type="Ljung")
arch1<-garch(sqr.residuals,order=c(0,6),grad="numerical",trace=FALSE)
summary(arch1)
arch2<-garch(sqr.residuals,order=c(0,8),grad="numerical",trace=FALSE)
summary(arch1)

#plot(sqr.residuals)
plot(R^2)
acf(R^2)
#pacf(sqr.residuals)

for(i in 0 : 9){
arch.y<-garchFit(~garch(0,i),data=R,trace=FALSE)
 
cat("the arch term is ",i,"\n")
summary(arch.y)
}
#############absolute values
#abs<-dx2-R