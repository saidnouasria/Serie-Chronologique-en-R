# exercice01 :

a<-c("janvier", "février", "mars", "avril", "mai")
print(length(a) )

print(a[1:3])

b <- a[c(1, 4)]
print(b)

print(a[-1])

print(sort(a))


# exercice02 :

vec1 <- seq(2, 50, by = 2)
vec1 

vec2 <- rep(0:9, each = 3)
vec2
 
vec3 <- rep(LETTERS, times = 1:26)
length(vec3)


#exercice03 :

vec4 <- c(paste("chr", 1:22, sep = ""), "chrX", "chrY")
vec4


#exercice04:

resultat <- function() {
  return((1:10)^2 - 1)
}

resultat()


