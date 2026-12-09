##! Script: "estadMas.r"                                         /
##- Sobre:  Calculo estadigrafos muestreo aleatorio simple      /
##+ Detalles: Para la variable volumen (m3/ha)                 /
##* Ejemplo: Datos de poblacion de juego                      /
##? Mas detalles: El script se organiza como sigue:          /
##  1. Parte seleccionando las variables de los elementos   /
## muestrales                        /
##  2. Con esos datos desarrolla los calculos  /
##! ---------------------------------------------------/ 
##                                                    /
##> Profesor: Christian Salas Eljatib                /
##? E-mail: christian.salas AT uchile DOT cl        /
## Web: https://eljatib.orgm                       /
##!===============================================/

#seleccionando la muestra de 12 elementos desde la poblacion
# asumamos los elementos
sample(1:400,12)
##asumamos los elementos muestrales con los siguientes ID
# 336 373 117 261 142 172  15 219 148 260 150  63
## y los respectivos valores de la variable aleatoria son
y<-c(124,  59, 153,0,212,147, 130,71, 259,0,265, 124)
length(y)
y
mean(y)
m.y<-mean(y)
m.y
sum(y)/length(y)
n <- length(y)
n
sum(y)/n
3**2
sum((y-m.y)^2)/(n-1)
var(y)
v.y <- var(y)
m.y
v.y
##desv. estandar
sqrt(v.y)
s.y<-sd(y) 
s.y
#coef. de variacion
s.y/m.y
cv.p<-100*s.y/m.y
cv.p

##error estandar de la media muestral
N<-400
n
v.y
f<-n/N
f
(1-f)
sqrt( (v.y/n) * (1-f) )
se.my<-sqrt( (v.y/n) * (1-f) )
se.my

100*se.my/m.y

##valor de t
df <- n - 1
conf <- 90 ##aqui usted puede cambiar el niv. confianza
alpha <- 1 - (conf/100)
alpha.2 <- alpha/2
t.value <- abs(qt(1 - alpha.2,df))
t.value

#error de muestreo, para nivel de confianza establecido
se.my*t.value
e.m <-se.my*t.value
#error de muestreo en %
100*e.m/m.y

#intervalo de confianza
lim.inf <- m.y-e.m
lim.inf
lim.sup <- m.y+e.m
lim.sup
c(lim.inf,lim.sup)

#@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@
#*´¨)
#¸.•´¸.•*´¨) ¸.•*¨)
#(¸.•´ (¸.•` ¤ Fin del script
