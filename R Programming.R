pr<-read.csv(file.choose(),header=TRUE,sep=",")
attach(pr)
set.seed(123)
#DATA TRANSFORMATION
pr1<-sample(1:nrow(pr),0.75*nrow(pr))
train<-pr[pr1,]
test<-pr[-pr1,]
install.packages("party")
library(party)
c_tree<-ctree(Type~.,data=pr)
head(pr)
library(survival)
s1<-Surv(Time,Status)
f<-survfit(s1~Treatment,data=pr)
plot(f,col=3:4,xlim=c(0,140),lty="solid",mark.time=TRUE,main="kaplanmaier curve",lwd=3,xlab="Time",ylab="survival probability)")
legend(80,0.9,legend=c("t1","t2"),col=3:4,lwd=3)
survdiff(s1~Treatment)
c=coxph(s1~Treatment+Age)
summary(c)



PR<-read.csv(file.choose(),header=TRUE,sep=",")
# principal coponent analysis
PR1<-sample(2,nrow(PR),replace=TRUE,prob=c(0.8,0.2))
taining<-PR[PR1==1,]
testing<-PR[PR1==2,]
pc<-prcomp(taining[-11],center=TRUE,scale=TRUE)
print(pc)
summary(pc)
plot(pc)
attributes(pc)
attributes(PR)
dc<-sample(1:nrow(PR),0.75*nrow(PR))
train<-PR[dc,]
test<-PR[-dc,]
library(party)
c_tree<-ctree(Type~.,data=PR)
plot(c_tree)
pred<-predict(c_tree,newdata=test)
table(pred,test$Type)
pr2<-PR
pr$Type<-NULL
kmean_s<-kmeans(pr2,4)
table(kmean_s$cluster,PR$Type)
plot(pr2[,4:5],col=kmean_s$cluster)
pairs(pr2,col=kmean_s$cluster)
points(kmean_s$centers[,4:5],col=kmean_s$cluster,pch="*",cex=4)