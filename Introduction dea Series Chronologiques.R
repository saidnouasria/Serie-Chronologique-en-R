library(readxl)
args(read_excel)
donnees <- read_excel('C:/Users/acer/Desktop/2CS S2/SC/donnees1.xlsx')
head(donnees)

serie1 <- donnees$série1
serie1
plot.ts(serie1,main="evolution",clab="temps",ylab="observations",col="red")







serie2 <- donnees$série2
serie2
plot.ts(serie2,main="evolution",clab="temps",ylab="observations",col="green")



serie3 <- donnees$série3
serie3
plot.ts(serie3,main="evolution",clab="temps",ylab="observations",col="blue")


donnees2=read_excel('C:/Users/acer/Desktop/2CS S2/SC/donnees1.xlsx',sheet=2)
serie4 <- donnees2$série4
serie4
length(serie4)
plot.ts(serie4,main="evolution",clab="temps",ylab="observations",col="cyan")

z <- function(t) {log(0.55*t+2)}
t <- 1:length(serie4)
lines(t, z(t), col = "red", lwd = 2)


e=ts(rnorm(100,1.5,3))
hist(e)

e1=ts(rnorm(200,0,2.5))
plot.ts(e1)
