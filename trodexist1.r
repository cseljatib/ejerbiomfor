##! Script: "trodexist1.r"                                          /
##+ Sobre:  Construccion de tabla de rodal y existencia            /
##- Detalles: El script se organiza como sigue:                   /
##  1. Calculo de densidad, area basal y volumen.   *#
##  2. Segrega la variable densidad por clases de   *#
##  diametro (i.e., tabla de rodal).                *#
##  3. Genera grafico de distribucion diametrica.   *#
##  4. Segrega la variable area basal, altura media,*#
##  y volumen por clases de diametro (i.e., tabla de*#
##  rodal y existencias).                           *#
##---------------------------------------------------------/ 
##                                                        /
##> Profesor: Christian Salas Eljatib                    /
## E-mail: christian.salas AT uchile DOT cl             /
## Web: https://eljatib.org                            /
##!===================================================/

##* @@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@
##- Paquetes
##* @@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@
library(datana)
library(biometrics)

##* @@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@
##- Datos
##* @@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@
data(eucaplot2)
head(eucaplot2)
#?eucaplot2
#~~~~~~~

#asigna de dataframe a objeto "df"
df<-eucaplot2

#superficie de la parcela de muestreo
df$sup.parce<-500

##==============================
##* 1) Calculo de densidad (N, i.e., numero de arb/ha)
##==============================
#i. factor de expansion
df$fe <- 10000/df$sup.parce
head(df)
#ii. la densidad N, en base a la parcela
nha <- sum(df$fe)
nha #en arb/ha

##==============================
##* 2. Listado de arbol con variables individuales
##==============================
##2a) Altura individual
# ya esta para todos los arboles
#2b) Volumen individual
#i. estimacion de volumen (alternativa simple, factor de forma)
ff <- 0.4 #factor de forma
#ii. calculo del volumen de cada arbol
df$v <- gtree(df$dap)*df$atot*ff
summary(df$v)

##==============================
##* 3. El listado de arboles "construido"
##==============================
trl<-df
head(trl)

descstat(data=trl,y=c("dap","atot","v"))

##===================================
##* 4. Variables de estado de rodal
##===================================
##solo variables que dependen exclusivamente del diametro y conteo
varngd.pp<- standvar(data=trl,plot.area="sup.parce",d="dap")
varngd.pp

##+ agregando a lo anterior, la variable altura ('h') y una mas agregada
#* note el uso de la opcion update implementado para standvar()
update(varngd.pp,h="atot",y="v")

var.pplot<-update(varngd.pp,h="atot",y="v")
var.pplot

var.pplot$nha


##===================================
##* 5) Tabla de rodal
#==============================
#i. sobre amplitud de clases de diametros a emplear
range(trl$dap)
diff(range(trl$dap))/2
w.amp <- 2
#5a). asignacion de clase diametrica a cada arbol
##* funcion assigncl() de paquete datana
head(trl)
trl<-assigncl(data=trl,variable = "dap",wclass = w.amp)
unique(trl$dap.cl)
sort(unique(trl$dap.cl))
trl

#camino "largo" para crear una tabla rodal
#en general es esto
tapply(trl$fe, trl$dap.cl, sum)
#comparar el resultado de 
sum(tapply(trl$fe, trl$dap.cl, sum))
#....con
nha
#=====================================================================
##* 5b) Empleando la funcion stantab() para constuir la tabla de rodal
#=====================================================================
trod<-sizedtab(data=trl,plot.area="sup.parce",y.for.class = "dap",
         yclass.amp = w.amp)
trod
#comparando
sum(trod$nha.cl)
nha

##========================================
##* 5c) Grafico de distribucion diametrica
#=========================================
##Graficando la distribucion diametrica de la densidad
sizedplot(trod,xlab="Clase diamétrica (cm)",ylab="Densidad (arb/ha)")


##===================================
##* 6) Tabla de rodal y existencias
#====================================
## Implica activar opciones 'y', 'htree.var' y 'vtree.var' de la
##  funcion 'sizedtab()'. 
## Para eso emplearemos la alternativa update() implementada para
## la funcion sizedtab(), como sigue
update(trod, htree.var = "atot",vtree.var = "v",y="v")
## replica todo lo que definio al objeto 'trod', con nuevas o
#diferentes opciones

#y si quieremos agregar el area basal por clase diametrica, entonces
tre<-update(trod, htree.var = "atot",vtree.var = "v",y="v",
            want.basal.area = TRUE)

tre

#comparar el resultado de 
sum(tre$gha.cl)
#....con
gha<-var.pplot$gha; gha

#5b) Volumen por clase diametrica
sum(tre$vha.cl)
#....con
vha<-var.pplot$vha;vha

##Distribucion del volumen por clase diametrica
sizedplot(tre,y="vha.cl",ylab="Volumen (m3/ha)",
          xlab="Clase diametrica (cm)")


#*================================================================
#Bonuses: 
#*==============================
##+ Prepara tabla de rodal y existencia que
# incluya una fila con el total
#opcion 'add.total.row'
tre.tot<-update(tre, add.total.row = TRUE)
tre.tot

#~~~~~~~~
##+ Guarda esta ultima tabla de rodal y existencia, que incluye 
## una fila con el total, a un archivo fisico. 
## (Activar la siguiente linea)
#write.csv(tre.tot,file="tabrodalEx.csv",row.names=FALSE)
#~~~~~~~~
##+ Como se debe calcular la altura media del rodal, a partir de una
# tabla de rodal y existencias?
#Hint: revise el calculo de la media ponderada.....
#*================================================================

#╔═════════════════╗
#║ Fin del script! ║
#╚═════════════════╝
