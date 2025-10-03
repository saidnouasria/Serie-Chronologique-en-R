
library(readxl)

setwd("C:/Users/acer/Desktop")

data <- read_excel("./2cs s2/sc/donnees4.xlsx")

x1 <- data$X1
x2 <- data$X2
x3 <- data$X3
x4 <- data$X4
x5 <- data$X5
x6 <- data$X6
plot.ts(x1, main="Série X1", ylab="Valeurs", xlab="Temps")
plot.ts(x2, main="Série X2", ylab="Valeurs", xlab="Temps")
plot.ts(x3, main="Série X3", ylab="Valeurs", xlab="Temps")
plot.ts(x4, main="Série X4", ylab="Valeurs", xlab="Temps")
plot.ts(x5, main="Série X5", ylab="Valeurs", xlab="Temps")
plot.ts(x6, main="Série X6", ylab="Valeurs", xlab="Temps")

####### x1

t<-1:length(x1)
tend<-lm(x1~t)
summary(tend)


adf <- adf.test(x1, alternative = "stationary", k = 0)
print(adf)

x1d <-diff(x1)

adf <- adf.test(x1d, alternative = "stationary", k = 0)
print(adf)
####### x2

t<-1:length(x2)
tend<-lm(x2~t)
summary(tend)


adf <- adf.test(x2, alternative = "stationary", k = 0)
print(adf)


####### x3

t<-1:length(x3)
tend<-lm(x3~t)
summary(tend)


adf <- adf.test(x3, alternative = "stationary", k = 0)
print(adf)

x3d=diff(x3)
adf <- adf.test(x3d, alternative = "stationary", k = 0)
print(adf)
####### x4

t<-1:length(x4)
tend<-lm(x4~t)
summary(tend)


adf <- adf.test(x4, alternative = "stationary", k = 0)
print(adf)

####### x5

t<-1:length(x5)
tend<-lm(x5~t)
summary(tend)


adf <- adf.test(x5, alternative = "stationary", k = 0)
print(adf)

x5d=diff(x5)
adf <- adf.test(x5d, alternative = "stationary", k = 0)
print(adf)
####### x6

t<-1:length(x6)
tend<-lm(x6~t)
summary(tend)


adf <- adf.test(x6, alternative = "stationary", k = 0)
print(adf)