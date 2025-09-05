#install.packages("psych")
#install.packages("ggplot2")
library(psych)
library(ggplot2)
library(reshape2)
#read data
mydata<-read.table("exp_eg.csv", sep = ",",header = TRUE)
head(mydata)


#summary
describe(mydata[,1:9],skew=F,ranges=F)

#standardization
mydatas<-scale(mydata[,1:9])
head(mydatas)

#Squared Euclidean distance
mydist<-dist(mydatas,method="euclidean")^2
mydist

#Single linkage
#method includes: "ward.D", "sin", "com", "ave", "cen"
fit <- hclust(mydist, method="single")
#clustering histroy
history<-cbind(fit$merge,fit$height)
history

#distance plot
ggplot(mapping=aes(x=1:length(fit$height),y=fit$height))+
  geom_line()+
  geom_point()+
  labs(x="stage",y="height")

#dendrogram
par(mar=c(1,4,1,1))
plot(fit,hang=-1)

#4-cluster solution
cutree(fit, k=4) #cluster index
sol <- data.frame(cluster=cutree(fit, k=4),id=mydata$case)
sol

#Ward's method
#dist<-dist(exp,method="euclidean")^2
fit <- hclust(mydist, method="ward.D")
history<-cbind(fit$merge,fit$height)
history

ggplot(mapping=aes(x=1:length(fit$height),y=fit$height))+
  geom_line()+
  geom_point()+
  labs(x="stage",y="height")

plot(fit,hang=-1)

#clustering
sol <- data.frame(cluster=cutree(fit,k=4),mydatas,id=mydata$case)
sol[ order(sol$cluster),c(1,11) ]

#cluster means
tb<-aggregate(x=sol[,2:10], by=list(cluster=sol$cluster),FUN=mean)
print(tb,digits=2)

#profile plot
tbm<-melt(tb,id.vars='cluster')
tbm$cluster<-factor(tbm$cluster)
ggplot(tbm, 
       aes(x = variable, y = value, group = cluster, colour = cluster)) + 
  geom_line(aes(linetype=cluster))+
  geom_point(aes(shape=cluster)) +
  geom_hline(yintercept=0) +
  labs(x=NULL,y="mean")

#1-way ANOVA
sol$cluster<-factor(sol$cluster)
fit<-lm(food~cluster,sol)
#summary(fit)
anova(fit)

fit<-lm(transpor~cluster,sol)
anova(fit)

fit<-lm(living~cluster,sol)
anova(fit)

fit<-lm(commun~cluster,sol)
anova(fit)

fit<-lm(entertai~cluster,sol)
anova(fit)

fit<-lm(other~cluster,sol)
anova(fit)

fit<-lm(cloth~cluster,sol)
anova(fit)

fit<-lm(educatio~cluster,sol)
anova(fit)

fit<-lm(saving~cluster,sol)
anova(fit)

#chi-square
mydata$shop<-factor(mydata$shop,levels=1:3,labels=c('department','supermarket','grocer'))
table(mydata$shop,sol$cluster)
prop.table(table(mydata$shop,sol$cluster),2)*100
chisq.test(mydata$shop,sol$cluster)
