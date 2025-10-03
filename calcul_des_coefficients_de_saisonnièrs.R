# Réponse 1##########################################################
#####################################################################

saison_add<-function(X){
  n=length(X)
  # calculer les moyennes mobiles d'ordre p=2*m=
  mm<- rep(0,n) 
  p<-4   #  l'ordre de la moyenne mobile
  m<-2    # avec P=2*m
  d<-1+m
  f<-n-(m)
  for (t in d:f ) {
    mm[t]=((X[t-2]+X[t+2])/2+X[t-1]+X[t]+X[t+1])/p
  }
  # Calculer les différence X-mm
  Y<- rep(0,n)
  for (t in d:f ) {
    Y[t]=X[t]-(mm[t])      
  }
  # donner la première estimation des coefficients de saisonnalité
  p<-4
  s<-c(0,0,0,0)
  ss<-0
  for (t in 1:p){
    z<-0
    for (i in 1:4){
      j<-t+4*(i-1)
      ss<-Y[j]
      if (ss==0) {
        z<-z+1
      }
      s[t]<-s[t]+Y[j]
    }
    l<-p-z
    s[t]<-s[t]/(l)
  }
  # Calculer la moyenne des coefficients saisonniers 
  ms=mean(s)
  # ajuster les coefficients saisonnièrs 
  for (i in 1:4){
    s[i]=s[i]-ms
  }     
  return(s)
}

# Réponse 2##########################################################
#####################################################################

saison_multi<-function(X){
  n=length(X)
  # calculer les moyennes mobiles d'ordre p=2*m=
  mm<- rep(0,n) 
  p<-4   #  l'ordre de la moyenne mobile
  m<-2    # avec P=2*m
  d<-1+m
  f<-n-(m)
  for (t in d:f ) {
    mm[t]=((X[t-2]+X[t+2])/2+X[t-1]+X[t]+X[t+1])/p
  }
  # Calculer les repports X/mm
  Y<- rep(0,n)
  for (t in d:f ) {
    Y[t]=X[t]/(mm[t])      
  }
  # donner la première estimation des coefficients de saisonnalité
  p<-4
  s<-c(0,0,0,0)
  ss<-0
  for (t in 1:p){
    z<-0
    for (i in 1:4){
      j<-t+4*(i-1)
      ss<-Y[j]
      if (ss==0) {
        z<-z+1
      }
      s[t]<-s[t]+Y[j]
    }
    l<-p-z
    s[t]<-s[t]/(l)
  }
  # Calculer la moyenne des coefficients saisonniers 
  ms=mean(s)
  # ajuster les coefficients saisonnièrs 
  for (i in 1:4){
    s[i]=s[i]/ms
  }     
  return(s)
}

# Réponse 3##########################################################
#####################################################################
library(readxl)
args(read_excel)
data<-read_excel("données2.xlsx") # Importer les donnée du fichier Excel

X0<-na.omit(data$X0)    # extraire la série X0 des données
S0<-saison_add(X0)   # estimer les coefficients de saisonnalité selon le modèle additif
S0  # afficher les coefficients


X1<-na.omit(data$X1)    # extraire la série X1 des données
S1<-saison_multi(X1)   # estimer les coefficients de saisonnalité selon le modèle multiplicatif
S1  # afficher les coefficients
