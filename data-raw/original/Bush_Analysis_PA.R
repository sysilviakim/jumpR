#This works by successively subtracting off random effect house effects.
#The previous one successively reweighted.

#Required libraries.
 	library(foreign)
 	library(gss)
 

#Load the data.
	Data1.b<-read.dta("allpolls.dta")
	Data1.b$dates

#Clean up the data.
 	drop<-which(is.na(Data1.b$approv)==T)
	date2<-Data1.b$enddate[-drop]
	date2<-as.Date(date2)
	canpop2<-as.numeric(Data1.b$approv[-drop])
	poll2<-Data1.b$pollname[-drop]
	drop.poll<-which(table(poll2)<3)
	poll.list<-sort(unique(poll2))
	for(i in names(which(table(poll2)<3))) poll2[poll2<3]<-"OTHER"
	poll2<-as.factor(poll2)
	date<-date2[sort.int(date2,index.return=T)$i]
	canpop<-canpop2[sort.int(date2,index.return=T)$i]
	poll<-poll2[sort.int(date2,index.return=T)$i]

#Plot the raw data.
	plot(date,canpop)
	title("Raw Data")
 
#Format the spline fit and running average.
	date.num<-as.numeric(date)
	run.ave<-NULL
	for(i in 1:length(canpop))
		run.ave[i]<-mean(canpop[which(abs(as.numeric(as.Date(date)[i])-as.numeric(as.Date(date)))<8)])


#Run the spline and mixed penalty.
	ss1.orig<-ssanova(canpop~date.num,method="m",nbasis=200)
	ss1.orig.fit<-fitted(ss1.orig)
  	mixpen.canpop<-mix.pen(date,canpop,k=5,monitor=T,nbasis=200)
#  	mixpen.canpop2<-mix.pen(date,canpop,k=8,a=1.4,monitor=T,nbasis=100,method="v")
	-cor( (canpop-mixpen.canpop$y)[1:1532],(canpop-mixpen.canpop$y)[2:1533])
#	system.time(mix.pen(date,canpop,k=5,monitor=T,nbasis=200))
#############################################################
#Run the kalman filter

#Format the data and run the Kalman Filter.
	date.wk<-trunc(as.numeric(date))
	canpop.wk<-tapply(canpop,INDEX=date.wk,FUN=mean)
	arima.fit<-StructTS(canpop.wk,type="level")$fit[,1]
	arima2.fit<-NULL
	for(i in 1:length(table(date.wk))) arima2.fit<-c(arima2.fit,rep(arima.fit[i],table(date.wk)[i]) )
	
plot(date,canpop,col=gray(.5),cex=.5)
lines(date,fitted(ss1.orig),col="red",lwd=2)
lines(date,mixpen.canpop$y,col="blue",lwd=2)
lines(date,arima2.fit)
	
	













#


























