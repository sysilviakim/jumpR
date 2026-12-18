#Read in the data.
	Data.nom<-read.table("NOMINATE_HOUSE.txt")
	dem<-which(Data.nom$V5%in%100:199)
	rep<-which(Data.nom$V5%in%c(200:299,29))
	#31731 are dem or rep out of 31731
#Find the medians of first dim NOMINATE.
	med.quant<-function(X) quantile(X,pr=c(.5))
	med.cong<-unlist(tapply(Data.nom$V7,INDEX=Data.nom$V1,FUN=med.quant))
	index.cong<-sort(rep(seq(1790,2006,2),1))
	index.dem<-sort(rep(unique(Data.nom$V1[dem]),1))
	index.rep<-sort(rep(unique(Data.nom$V1[rep]),1))
	med.dem<-unlist(tapply(Data.nom$V7[dem],INDEX=Data.nom$V1[dem],FUN=med.quant))
	med.rep<-unlist(tapply(Data.nom$V7[rep],INDEX=Data.nom$V1[rep],FUN=med.quant))

#Run the original ssanova.
	ss1.cong<-ssanova(med.cong~index.cong,method="m",nbasis=length(unique(index.cong)))
	ss1.dem<-ssanova(med.dem~index.dem,method="m",nbasis=length(unique(index.dem)))
	ss1.rep<-ssanova(med.rep~index.rep,method="m",nbasis=length(unique(index.rep)))

#Run the mixpen models models.
  	mixpen1.cong<-mix.pen(index.cong,med.cong,k=6,nbasis=length(unique(index.cong)),method="m")
  	mixpen1.dem<-mix.pen(index.dem,med.dem,k=6,nbasis=length(unique(index.dem)),method="m")
  	mixpen1.rep<-mix.pen(index.rep,med.rep,k=6,nbasis=length(unique(index.rep)),method="m")
	mixpen1.cong$breaks
	mixpen1.dem$breaks<-seq(1788,2004,2)[mixpen1.dem$breaks]
	mixpen1.rep$breaks<-seq(1788,2004,2)[mixpen1.rep$breaks]

#Plot stuff.
	plot(index.cong,med.cong,type="l",lty=3)
	lines(index.cong,mixpen1.cong$y,col="blue",lwd=2)
	lines(index.cong,fitted(ss1.cong),col="red",lwd=2)
	text(mixpen1.cong$breaks[1:(mixpen1.cong$min.BIC-1)],0,
		labels=mixpen1.cong$breaks[1:(mixpen1.cong$min.BIC-1)])

	plot(seq(1790,2006,2)[index.dem],med.dem,type="l",lty=3,ylim=c(-1,1))
	lines(seq(1790,2006,2)[index.dem],mixpen1.dem$y,
		col="blue",lwd=2)
	lines(seq(1790,2006,2)[index.dem],fitted(ss1.dem),col="red",lwd=2)

	lines(index.cong,med.cong,type="l",lty=3)
	lines(index.cong,mixpen1.cong$y,col="blue",lwd=2)
	lines(index.cong,fitted(ss1.cong),col="red",lwd=2)
	text(mixpen1.cong$breaks[1:(mixpen1.cong$min.BIC-1)],0,
		labels=mixpen1.cong$breaks[1:(mixpen1.cong$min.BIC-1)])

	lines(seq(1790,2006,2)[index.rep],med.rep,type="l",lty=3)
	lines(seq(1790,2006,2)[index.rep],mixpen1.rep$y,
		col="blue",lwd=2)
	lines(seq(1790,2006,2)[index.rep],fitted(ss1.rep),col="red",lwd=2)

#Published plots.
	#postscript("nominate.ps",height=6,width=4)
	par.old<-par(mfrow=c(2,2),mai=c(.5, 0.76875, 0.76875, 0.3375))
	plot(index.cong,med.cong,xlab="Year",ylab="DW-NOMINATE",main="Raw Data")
	plot(index.cong,med.cong,xlab="Year",ylab="",main="Our Algorithm")	
	lines(index.cong,mixpen1.cong$y,lwd=2)
	plot(index.cong,med.cong,xlab="Year",ylab="DW-NOMINATE",main="Spline")
	lines(index.cong,fitted(ss1.cong),lwd=2)
	plot(index.cong,med.cong,xlab="Year",ylab="",main="Kalman")
	lines(index.cong,StructTS(med.cong)$fit[,1],lwd=2)
	par(par.old)
	#dev.off()

#Dates selected:
#1912,1896,1876,1932,1920,1802