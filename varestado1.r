##! Script: "varestado1.r"                                       /
##- Sobre:  Calculo de variables de estado, nivel agregado      /
##+ Detalles: Estimacion de densidad y area basal              /
##* Ejemplo: Datos de una parcela de muestreo (data=eucaplot2)/
##? Mas detalles: El script se organiza como sigue:          /
##  1. Calculo de densidad y area basal             *#
##  2. Calcula de las variables anteriores, pero    *#
##  segregado por niveles de un factor.             *#
##! -----------------------------------------------------/
##                                                      /
##> Profesor: Christian Salas Eljatib                  /
##? E-mail: christian.salas AT uchile DOT cl          /
## Web: https://eljatib.com                          /
##!=================================================/

##!@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@
##+## I. Datos a emplear
##!@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@
library(datana)
library(biometrics)
data(eucaplot2)
head(eucaplot2)
#?eucaplot2
#~~~~~~~

#asinacion de dataframe a objeto "df"
df<-eucaplot2

df$sup.parce<-500 #sup. de la parcela de muestreo
#==============================
#1) Calculo de variables N y G
#==============================
#-----
#1a. Calculo de la densidad (o "N" segun la iufro)
#i. factor de expansion
df$fe <- 10000/df$sup.parce
head(df)
#ii. la densidad a nivel "de rodal" (N)
nha <- sum(df$fe)
nha #en arb/ha

#-----
#1b. Calculo del area basal (o "G" segun la iufro)
#i. area basal de cada arbol
gtree(x=df$dap)
summary(gtree(x=df$dap))

#ii. area basal de cada arbol expandida a la hectarea
df$garb.ha <- gtree(x=df$dap) * df$fe
head(df)

#iii. el area basal a nivel de "rodal" (G)
gha <- sum(df$garb.ha)
gha

#=====================
#2) Variables de estado segregadas por niveles de un factor
#=====================
#i. se empleara como factor la clase de copa
unique(df$clase.copa)
table(df$clase.copa)

#-----
#2a. densidad por cada clase de clase de copa
tapply(df$fe,df$clase.copa,sum)
#comparar este resultado con la densidad total
nha

#-----
#2b. area basal por cada clase de clase.copa
tapply(df$garb.ha,df$clase.copa,sum)
#comparar este resultado con el area basal total
gha

#╔═════════════════╗
#║ Fin del script! ║
#║ Atte.           ║
#║ El profesor     ║
#╚═════════════════╝
