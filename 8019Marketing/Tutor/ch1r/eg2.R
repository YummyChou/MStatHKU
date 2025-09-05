#install.packages("psych")
#install.packages("ggplot2")
library(psych)
library(ggplot2)

mydata<-read.table("faces.csv", sep = ",",header = TRUE)
head(mydata)

#Squared Euclidean distance = number of misatched
#number of  mismatched
mydist<-dist(mydata[,2:6],method="euclidean")^2
mydist

#complete linkage
fit <- hclust(mydist, method="com")
history<-cbind(fit$merge,fit$height)
history

#plot of distances
ggplot(mapping=aes(x=1:length(fit$height),y=fit$height))+
  geom_line()+
  geom_point()+
  labs(x="stage",y="height")

#dengrogram
par(mar=c(2,5,1,1))
plot(fit,hang=-1)

#3-cluster solution
#cutreee() cut a tree into clusters
#tree= tree produced by hclust()
#k= number of clusters
sol <- data.frame(cluster=cutree(tree=fit, k=3),mydata)
sol[order(sol[,1]),1:2]
table(sol[,1])

#crosstab
t<-table(sol$cluster,sol$sex)
prop.table(t,1)
t<-table(sol$cluster,sol$glasses)
prop.table(t,1)
t<-table(sol$cluster,sol$moustache)
prop.table(t,1)
t<-table(sol$cluster,sol$smile)
prop.table(t,1)
t<-table(sol$cluster,sol$hat)
prop.table(t,1)

