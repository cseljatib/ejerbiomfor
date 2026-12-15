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
library(datana)
library(biometrics)
data(eucaplot2)
head(eucaplot2)
#?eucaplot2
#~~~~~~~

#asinacion de dataframe a objeto "df"
df<-eucaplot2
#==============================
#1) Calculo de densidad
#==============================
#1a) Densidad del rodal (arb/ha)
#i. factor de expansion
df$sup.parce<-500

#==============================
#1) Calculo de N por parcela
#==============================
#1a) densidad por parcela
#i. factor de expansion
df$fe <- 10000/df$sup.parce
head(df)
#ii. la densidad N, en base a la parcela
nha <- sum(df$fe)
nha #en arb/ha


#1b) Volumen individual
#i. estimacion de volumen (alternativa simple, factor de forma)
ff <- 0.4 #factor de forma
#ii. calculo del volumen de cada arbol
df$v <- gtree(df$dap)*df$atot*ff
summary(df$v)

head(df)

##solo variables que dependen exclusivamente del diametro y conteo
varngd.pp<- standvar(data=df,plot.area="sup.parce",d="dap")
varngd.pp

##+ agregando a lo anterior, la variable altura ('h') y una mas agregada
#* note el uso de la opcion update implementado para standvar()
update(varngd.pp,h="atot",y="v")

var.pplot<-update(varngd.pp,h="atot",y="v")
var.pplot

var.pplot$nha

#==============================
#2) Tabla de rodal
#==============================
#2a). sobre amplitud de clases de diametros a emplear
range(df$dap)
diff(range(df$dap))/2
w.amp <- 2
#ii. asignacion de clase diametrica a cada arbol
##* funcion assigncl() de paquete datana
head(df)
df<-assigncl(data=df,variable = "dap",wclass = w.amp,name.class = "clase.d")
unique(df$clase.d)
sort(unique(df$clase.d))
df

#iii. Creando la tabla rodal
#en general es esto
tapply(df$fe, df$clase.d, sum)
#comparar el resultado de 
sum(tapply(df$fe, df$clase.d, sum))
#....con
nha
#==============================
#4b) Empleando la funcion stantab() para constuir la tabla de rodal
#==============================
trod<-standtab(data=df,plot.area="sup.parce",y.for.class = "dap",
         yclass.amp = w.amp)
trod
#comparando
sum(trod$nha.cl)
nha

#==============================
#4c) Grafico de distribucion diametrica
#==============================
barplot(trod$nha.cl,las=1,col="gray",xlab="Clase diametrica (cm)",
        ylab="Densidad (arb/ha)",names.arg = trod$dap.class)
abline(h=0)



#Tabla de rodal que incluye el area basal
standtab(data=df,plot.area="sup.parce",y.for.class = "dap",
         yclass.amp = w.amp,want.basal.area = TRUE)


#==============================
#5) Tabla de rodal y existencias
#==============================
tre<-standtab(data=df,plot.area="sup.parce",y.for.class = "dap",
              yclass.amp = w.amp,want.basal.area = TRUE,
              htree.var = "atot",y="v",vtree.var = "v")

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
barplot(tre$vha.cl,las=1,col="yellow",
        ylab="Volumen (m3/ha)", xlab="Clase diametrica (cm)",
        names.arg = tre$dap.class)
abline(h=0)


#*================================================================
#Bonuses: 
#*==============================
##+ Prepara tabla de rodal y existencia que
# incluya una fila con el total
#opcion 'add.total.row'
tre.total<-update(tre, add.total.row = TRUE)
tre.total

#~~~~~~~~
##+ Guarda esta ultima tabla de rodal y existencia, que incluye 
## una fila con el total, a un archivo fisico. 
## (Activar la siguiente linea)
#write.csv(tre.total,file="tabrodalEx.csv",row.names=FALSE)
#~~~~~~~~
##+ Como se debe calcular la altura media del rodal, a partir de una
# tabla de rodal y existencias?
#Hint: repise el calculo de la media ponderada.....
#*================================================================

#╔═════════════════╗
#║ Fin del script! ║
#╚═════════════════╝
