##! Script: "varestado3.r"                                       /
##- Sobre:  Calculo de volumen de rodal, (lista de arboles)     /
##+ Detalles: Para estimacion de volumen fundamentalmente      /
##* Ejemplo: Funcion standvar() y con datos de una parcela de /
## muestreo (data=eucaplot2)                                 /
##? Mas detalles: El script se organiza como sigue:         /
##  1. Calculo de densidad y area basal.                   /
##  2. Calculo de volumen con un factor de forma.         /
##  3. Calculo de volumen con una funcion de volumen.    /
##! ----------------------------------------------------/
## Se busca ilustrar como cambia la estimacion de    *#
##  volumen individual, y la estimacion de dicha     *#
##  variable a nivel agregado, dependiendo de la     *#
##  alternativa de prediccion empleada.              *#
##                                                  /
##> Profesor: Christian Salas Eljatib              /
##? E-mail: christian.salas AT uchile DOT cl      /
## Web: https://eljatib.com                      /
##!=============================================/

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
##* 1) Calculo de la variable N
#==============================
#1a. Calculo de la densidad (o "N" segun la iufro)
#i. factor de expansion
df$fe <- 10000/df$sup.parce
head(df)
#ii. la densidad a nivel "de rodal" (N)
nha <- sum(df$fe)
nha #en arb/ha

#==============================
##* 2) Calculo variables de rodal--solo dependen del diametro
#==============================
##2a) que solo dependen exclusivamente del diametro y conteo
varngd.pp<- standvar(data=df,plot.area="sup.parce",d="dap")
varngd.pp
# es decir, N, G, y diametros representativos de rodal

#==============================
##* 3) Listado de arboles con variables necesarias
#==============================
#3a). Variable altura y volumen
# la altura la tenemos, nos falta estimar volumen
# Volumen del arbol mediante factor de forma
ff <- 0.3 #factor de forma
#i. calculo del volumen de cada arbol
df$v <- (gtree(x=df$dap))*df$atot*ff

#==============================
##* 4) El listado de arboles completo
#==============================
trl<-df  #el 'tree list'
head(trl)
descstat(data=trl,y=c("dap","atot","v"))

#==============================
##* 5) Calculo variables de rodal--todas
#==============================
##considere, adicionar a la funcion anterior, la variable altura 'h' 
#y una mas agregada, en este caso el volumen.
update(varngd.pp,h="atot",y="v")

var.pplot<-update(varngd.pp,h="atot",y="v")
var.pplot

var.pplot$nha


#=====================
##* 6) Estimacion de volumen mediante un modelo de volumen
#=====================
#i. mediante una funcion de volumen
df$v2 <- 0.0195213+0.0000282*(df$dap^2*df$atot)

var.pplot2<-update(varngd.pp,h="atot",y=c("v","v2"))
var.pplot2

##compare los objetos 'var.pplot' con 'var.pplot2'

#~~~~~~~~~
#Compare los volumenes de rodal, mediante ambas alternativas
# de estimacion del volumen individual
c(var.pplot2$vha,var.pplot2$v2ha)


#╔═════════════════╗
#║ Fin del script! ║
#╚═════════════════╝
