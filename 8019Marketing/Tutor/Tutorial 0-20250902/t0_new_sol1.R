#q1
x<-c(1,2,-1)
y<-c(0.4,5,8)
A<-matrix(c(
  4,-3,1,
  0.5,2,2,
  6,7,-2
),byrow=T,nrow=3)
B<-matrix(c(
  -1,2,
  1,-2,
  3,1
),byrow=T,ncol=2)

#a
A %*% (2.3*x-y/7)
z<-2.3*x-y/7
A %*% (z)

#b
x %*% y

#c
outer(x,y,'*')
t(t(x)) %*% t(y)

#d
solve(A) %*% B
solve(A,B)


#q2
testdat1<-read.csv(file="dat1.csv",header=T)

#q3
testdat2<-read.table(file="dat1.dat")
colnames(testdat2)<-colnames(testdat1)

#q4
#a
blood<-read.table(text="
name	age	gender	low.bp	high.bp
Schenk	30	1	-8	-1
Voss	32	1	7	6
Steen	35	2	-2	4
Thompson	35	2	10	2
Blondel	35	1	-2	5
Plaziat	35	2	0	3
Bright	35	1	-2	4
'De Wit'	40	1	1	2
                  ",header=T)

#b
#setwd("d:/temp")
save(blood,file="blood.RData")

#c
write.table(blood,file="blood.dat")

#d
write.csv(blood,file="blood.csv")

#e
blood

#f
#install.packages("psych")
library(psych)
describe(blood[,c(2,4,5)])
table(blood["gender"])

#g
#install.packages("ggplot2")
library(ggplot2)
ggplot(data=blood,aes(x=low.bp,y=high.bp)) +
  geom_point()

#q5
load(file="dat1.RData")

#a
dat1[2:5,]

#b
dat1[c(6,8),c("Age","RunTime")]

#c
nrow(dat1)
ncol(dat1)
dim(dat1)

#d
dat2<-dat1
dat2$ox2<-dat2$Oxygen^2

#e
dat3<-dat2
dat3$RunTIme<-NULL

#f
dat4<-dat2[,c("Oxygen","RunTime")]
dat4

#g
colnames(dat2)[3]<-"ox"

#h
dat5<-dat1[dat1$Oxygen>40,]

#q6
#a
f<-function(x1,x2,c) {
  f<-sqrt(x1+x2-c/5)
  return(f)
}

#b
f(10,6,2)

#c
load('data4.RData')
mx<-mean(data4$x)
data4$z<-f(data4$x,data4$y,mx)
summary(data4)
