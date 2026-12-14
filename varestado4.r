##! Script: "varestado4.r"                                       /
##- Sobre:  Calculo de variables de estado--nivel agregado      /
##+ Detalles: Para estimacion de volumen y biomasa (como ej.)  /
##* Ejemplo: Funcion standvar() y con datos de una parcela de /
## muestreo (data=eucaplot2)                                 /
##? Mas detalles: El script se organiza como sigue:          /
##  1. Calculo de volumen con una funcion de volumen,       / 
##  2. Estimacion simple de biomasa y carbono              /
## a nivel de rodal.                                      /
##! ---------------------------------------------------/ 
##                                                    /
##> Profesor: Christian Salas Eljatib                /
##? E-mail: christian.salas AT uchile DOT cl        /
## Web: https://eljatib.com                        /
##!===============================================/

library(datana)
library(biometrics)
##!@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@
##+## I. Datos a emplear
##!@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@
#asinacion de dataframe a objeto "df"
df<-eucaplot2

df$sup.parce<-500 #sup. de la parcela de muestreo
#==============================
#1) Calculo de la variable N
#==============================
#1a. Calculo de la densidad (o "N" segun la iufro)
#i. factor de expansion
df$fe <- 10000/df$sup.parce
head(df)
#ii. la densidad a nivel "de rodal" (N)
nha <- sum(df$fe)
nha #en arb/ha

#==============================
#2) Calculo variables de rodal--solo dependen del diametro
#==============================
##2a) que solo dependen exclusivamente del diametro y conteo
varngd.pp<- standvar(data=df,plot.area="sup.parce",d="dap")
varngd.pp
# es decir, N, G, y diametros representativos de rodal

#==============================
#3) Listado de arboles con variables necesarias
#==============================
#3a). Variable altura
# la altura la tenemos
#3b). Variable volumen individual
# estimandolo mediante factor de forma
ff <- 0.3 #factor de forma
#i. calculo del volumen de cada arbol
df$v <- (gtree(x=df$dap))*df$atot*ff

#ii. estimar volumen mediante una funcion de volumen
df$v2 <- 0.0195213+0.0000282*(df$dap^2*df$atot)
#3c). Variable biomasa individual
##mediante densidad de la madera
dm <- 550 #kg/m3
df$w <- df$v2*dm
#3d). Variable carbono individual
##supuesto: la mitad de la biomasa es carbono
df$carb <- df$w/2

#==============================
#4) El listado de arboles completo
#==============================
trl<-df  #el 'tree list'
head(trl)
descstat(data=trl,y=c("dap","atot","v2","w","carb"))

#==============================
#5) Calculo variables de rodal-- densidad, area basal, diam, altura y
# volumen 
#==============================
##5a) usando funcion standvar() de biometrics
var.pplot<-standvar(data=trl,plot.area="sup.parce",d="dap",
                    h="atot",y="v")
var.pplot
##5b) considerando mas variables agregadas
##considere, adicionar a la opcion 'y' mas variables agregadas.
update(var.pplot,y=c("v","v2","w","carb"))

var.pplot2<-update(var.pplot,y=c("v","v2","w","carb"))
var.pplot2

##compare los objetos 'var.pplot' con 'var.pplot2'


#╔═════════════════╗
#║ Fin del script! ║
#║ Atte.           ║
#║ El profesor     ║
#╚═════════════════╝
