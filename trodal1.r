##! Script: "trodal1.r"                                             /
##+ Sobre:  Construccion de tabla de rodal y grafico distribucion  /
##  diametrica.                                                   /
##- Detalles: El script se organiza como sigue: calculo de       /
##  densidad; segrega la variable anterior por clases de        /   
##  diametro, o clases diametricas (tabla de rodal); y crea    /  
##  grafico de distribucion diametrica.                       /
##- Ejemplo: Emplea datos provenientes de una parcela de     /
##*  muestreo (dataframe= eucaplot2).                       /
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
head(eucaplot2)
#Activar siguiente linea para ver metadata
#?eucaplot2

#asigna de dataframe a objeto "df"
df<-eucaplot2

#superficie de la parcela de muestreo
df$sup.parce<-500
dim(df)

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
##* 2. El listado de arboles (con variables necesarias)
##==============================
trl<-df
head(trl)

descstat(data=trl,y=c("dap","atot"))

##===================================
##* 3) Tabla de rodal
#==============================
#i. sobre amplitud de clases de diametros a emplear
range(trl$dap)
diff(range(trl$dap))/2
w.amp <- 2
##* 3a). asignacion de clase diametrica a cada arbol
##. funcion assigncl() de paquete datana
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
##* 3b) Usando la funcion sizedplot() para constuir la tabla de rodal
#=====================================================================
trod<-sizedtab(data=trl,plot.area="sup.parce",y.for.class = "dap",
         yclass.amp = w.amp)
trod
#comparando
sum(trod$nha.cl)
nha

##========================================
##* 3c) Grafico de distribucion diametrica
#=========================================
##Graficando la distribucion diametrica de la densidad
sizedplot(trod,xlab="Clase diamétrica (cm)",ylab="Densidad (arb/ha)")

#@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@
##* . Bonus!!
#@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@
#==============================
##+ Prepara tabla de rodal que
# incluya una fila con el total
#==============================
#opcion 'add.total.row'
trod.tot<-update(trod, add.total.row = TRUE)
trod.tot

#~~~~~~~~
##Guarda esta ultima tabla de rodal, que incluye 
## una fila con el total, a un archivo fisico. 
## (Activar la siguiente linea)
#write.csv(trod.tot,file="tabrodal.csv",row.names=FALSE)
#~~~~~~~~

##+ Tabla de rodal que incluye el area basal
## Implica activar opcion 'want.basal.area' de funcion 'sizedtab()'
## Para eso emplearemos la alternativa update() implementada para
## la funcion sizedtab(), como sigue
update(trod, want.basal.area = TRUE)
## replica todo lo que definio al objeto 'trod', con nuevas o
#diferentes opciones


#╔══════════════════════╗
#║ Fin del script:      ║
#║ DisfRute el ejemplo! ║
#║ El profesor     ╔════╝
#╚═════════════════╝
