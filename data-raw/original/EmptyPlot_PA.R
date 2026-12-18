#This sets up an empty plot, with dates as specified along the bottom.
#This empty plot takes as a list 
emptyplot.2<-function(startdate="2007/1/1",enddate="2008/1/1",interval="months",
title="Popularity",asp=0,order="mdy",y.range=canpop,plot.grid=F,gray.grid=F){

 X<-seq(as.Date(startdate), as.Date(enddate), interval)
 Y<-seq(0,100,10)

 if (length(y.range)!=2)
  {ylim<-range(y.range[which(as.Date(date)>startdate&as.Date(date)<enddate)])}else{ylim<-y.range}

  plot(X,X,ylim=ylim,xlim=range(X),
  axes=F,xlab="",ylab="",asp=asp
 )

 labelX<-as.character(X)
  for(j in 2:length(X))if ( substr(X,1,4)[j]==substr(X,1,4)[j-1]){labelX[j]<-substr(labelX,6,10)[j]}

 title(title)
 axis(1,at=X,labels=labelX)
 axis(2,at=seq(0,100,10),labels=seq(0,100,10))

 demPal<-brewer.pal(9,"Blues")
 repPal<-brewer.pal(9,"Reds")

if (plot.grid) {
 for(i in 1:length(X)) segments(X[i],0,X[i],100,col=demPal[2])
 for(i in 1:length(Y)) segments(min(X),Y[i],max(X),Y[i],col=repPal[2])
}

if (gray.grid) {
 for(i in 1:length(X)) segments(X[i],0,X[i],100,col=gray(60))
 for(i in 1:length(Y)) segments(min(X),Y[i],max(X),Y[i],col=gray(60))
}

}
