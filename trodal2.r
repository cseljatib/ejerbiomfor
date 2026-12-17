##! Script: "trodal2.r"                                             /
##+ Sobre:  Construccion de tabla de rodal y grafico distribucion  /
##>  diametrica segregada por un factor.                          /
##- Detalles: El script se organiza como sigue: calculo de       /
##  densidad; segrega la variable anterior por clases de        /   
##  diametro, o clases diametricas (tabla de rodal); y crea    /  
##  grafico de distribucion diametrica.                       /
##- Ejemplo: Emplea datos provenientes de una parcela de     /
##*  muestreo (dataframe= llancahue2).                      /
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
head(llancahue2)
#Activar siguiente linea para ver metadata
#?llancahue2

#asigna de dataframe a objeto "df"
df<-llancahue2

#superficie de la parcela de muestreo
df$sup.parce<-130*70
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

descstat(data=trl,y=c("dap"))

##===================================
##* 3) Tabla de rodal
#==============================
#i. sobre amplitud de clases de diametros a emplear
range(trl$dap)
diff(range(trl$dap))/2
diff(range(trl$dap))/5
w.amp <- 5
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
sizedplot(trod,xlab="Clase diamétrica (cm)",
          ylab="Densidad (arb/ha)")


##===================================
##* 4) Tabla de rodal segregada por un factor
#==============================
table(trl$spec)
trod.spec<-update(trod, factvar="spec")
trod.spec

sizedplot(trod.spec,xlab="Clase diamétrica (cm)",
          ylab="Densidad (arb/ha)")
sizedplot(trod.spec, legend.pos = "topleft")

#cambiando colores
sizedplot(trod.spec, palette = "Viridis")
sizedplot(trod.spec, palette = "Set 2")
sizedplot(trod.spec, palette = "Blues 3")
sizedplot(trod.spec, palette = "Viridis", legend.title = "Species",
      xlab = "Diameter class (cm)", ylab="Density (trees/ha)")

#~~~~~~~~
##Guarda esta ultima tabla de rodal, que incluye 
## una fila con el total, a un archivo fisico. 
## (Activar la siguiente linea)
#write.csv(trod.tot,file="tabrodal.csv",row.names=FALSE)
#~~~~~~~~




#╔══════════════════════╗
#║ Fin del script:      ║
#║ DisfRute el ejemplo! ║
#║ El profesor     ╔════╝
#╚═════════════════╝
