library(readxl)
data <- read_excel('C:/Users/acer/Desktop/2CS S2/SC/données2.xlsx',sheet=2)
data1 <- read_excel('C:/Users/acer/Desktop/2CS S2/SC/données2.xlsx')
moyenne_mobile <- function(serie, n) {
  if (n %% 2 == 0) {
    stop("L'ordre de la moyenne mobile doit être impair pour un centrage correct.")
  }
  
  # Calcul de la moyenne mobile
  mm <- filter(serie, rep(1/n, n), sides=2)
  
  return(mm)
}

X <- data$X
X0 <-data1$X0
X1 <-data1$X1

moyenne_mobile(SX, 3)

saison_add<- function(X){
#Calculer les mm
n=length(X)

mm=rep(0,n)

p=4

m=2

d=1+m

f=n-m

for(t in d:f){
  mm[t]=(X[t-2]/2+X[t-1]+X[t]+X[t+1]+X[t+2]/2)/4
}

#Calculer les differences
y=rep(0,n)
for(t in d:f){
  y[t]=X[t]-mm[t]
}
y

#donner la 1ere estimation
s=rep(0,4)
ss=0
for (t in 1:p){
  z=0
  for(i in 1:4){
    j=t+4*(i-1)
    ss=y[j]
    if(ss==0){
      z=z+1
    }
    s[t]=s[t]+y[j]
  }
  l=p-z
  s[t]=s[t]/l
}

#Calculer la moyenne des s
ms=mean(s)


#ajuster les s
s=s-ms
return(s)
}
saison_add(X0)
saison_add(X1)





saison_mul<- function(X){
  #Calculer les mm
  n=length(X)
  
  mm=rep(0,n)
  
  p=4
  
  m=2
  
  d=1+m
  
  f=n-m
  
  for(t in d:f){
    mm[t]=(X[t-2]/2+X[t-1]+X[t]+X[t+1]+X[t+2]/2)/4
  }
  
  #Calculer les rapports
  y=rep(0,n)
  for(t in d:f){
    y[t]=X[t]/mm[t]
  }
  y
  
  #donner la 1ere estimation
  s=rep(0,4)
  ss=0
  for (t in 1:p){
    z=0
    for(i in 1:4){
      j=t+4*(i-1)
      ss=y[j]
      if(ss==0){
        z=z+1
      }
      s[t]=s[t]+y[j]
    }
    l=p-z
    s[t]=s[t]/l
  }
  
  #Calculer la moyenne des s
  ms=mean(s)
  
  
  #ajuster les s
  s=s/ms
  return(s)
}
saison_mul(X0)
saison_mul(X1)
X0
X1
X
plot(X,type="l")


##exo2

X15 <- ts(c(118.2,129,138.9,157.1))
plot(S15,type="l")

X16 <- ts(c(148.6,154.5,163,184))
lines(S16,t="l", col = "red", lwd = 2)
X17 <- ts(c(163.3,175.3,189.1,217.9))
lines(S17,t="l", col = "blue", lwd = 2)
X18 <- ts(c(186.3,198.8,211.4,247.5))
lines(S18,t="l", col = "green", lwd = 2)

ts.plot(X15, X16, X17, X18,
        col = c("blue", "red", "green", "purple"),
        lwd = 2,
        main = "Multiple Time Series Plot",
        xlab = "Time",
        ylab = "Observations",
        xlim=c(1,6),
        ylim=c(0,280)
)

seasonal_matrix <- matrix(X, nrow = 4, byrow = FALSE)

# Calcul de la moyenne empirique par année
x_i <- colMeans(seasonal_matrix)

# Calcul de l'écart-type par année
sigma_i <- apply(seasonal_matrix, 2, sd)

# Affichage des résultats
data.frame(Année = 1:4, Moyenne = x_i, Ecart_Type = sigma_i)

#donnees
donnees <- data.frame(x = x_i, y = sigma_i)

# Régression linéaire : 
modele <- lm(y ~ x, data = donnees)

# les coefficients
coefficients <- coef(modele)
print(coefficients)

plot(x_i, sigma_i, main = "Régression linéaire de σ en fonction de x", xlab = "Moyenne x_i", ylab = "Ecart-type σ_i", pch = 16, col = "blue")
abline(modele, col = "red", lwd = 2) 


library(TTR)

# Calcul des moyennes mobiles d'ordre 4
moyennes_mobiles <- SMA(X, n = 4)
print(moyennes_mobiles)

plot(X, type = "o", col = "blue", main = "Moyenne Mobile d’Ordre 4", xlab = "Temps", ylab = "Valeurs")
lines(moyennes_mobiles, col = "red", lwd = 2)
legend("topleft", legend = c("Série originale", "Moyenne mobile"), col = c("blue", "red"), lty = 1, pch = c(1, NA), lwd = 2)


S_add15 <- saison_add(X15)
S_add16 <- saison_add(X16)
S_add17 <- saison_add(X17)
S_add18 <- saison_add(X18)

S_add <- c(S_add15,S_add16,S_add17,S_add18)
S_mul<-saison_mul(X)
S_mul





