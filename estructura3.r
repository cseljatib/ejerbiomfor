#!==================================================*#
#- Script: "estructura3.r"
#* Sobre:  Genera una tabla de rodal y existencias  *#
#*  a partir de datos a nivel de arbol en varias    *#
#*  parcelas de muestreo. El script se organiza como*#
#*  sigue:                                          *#
#*  1. Calculo de densidad y area basal por parcela.*#
#*  2. Segrega la variable densidad media por clases*# 
#*  de diametro (i.e., tabla de rodal).             *#            
#*  3. Grafico la distribucion diametrica media.    *#
#*  4. Segrega la variable area basal media por     *#
#*  clases de diametro.                             *#
#*  5. Ajusta un modelo de altura-diametro          *#
#*  6. Predice altura, con modelo anterior, a los   *# 
#*  arboles no-muestra.                             *#
#*  7. Calculo de alt. media y volumen por parcela. *#
#*  8. Segrega la variable altura y volumen por     *#
#*  clases de diametro, para el muestreo.           *#
#*  9. Genera la tabla de rodal y existencias media.*#
#*                                                  *#
##---------------------------------------------------------/ 
##                                                        /
##> Profesor: Christian Salas Eljatib                    /
## E-mail: christian.salas AT uchile DOT cl             /
## Web: https://eljatib.org                            /
##!===================================================/

##* @@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@
library(datana)
#Datos a emplear
library(biometrics)
head(radiatapl2)
#?radiatapl2

#~~~~~~~

#asignacion de dataframe a objeto "df"
df<-radiatapl2

#~~~~
#revisando los datos
str(df)
head(df)
names(df)

#~~~~
#cuantas arboles hay?
n.arb <- nrow(df)

#~~~~
#cuantas parcelas hay?
unique(df$parce)
table(df$parce)
#en que se diferencian las dos previas lineas?

n.parcelas<-length(unique(df$parce))
n.parcelas
df$sup.parce<-150

#==============================
#1) Calculo de N 
#==============================
#1a) densidad por parcela
#i. factor de expansion
df$fe <- 10000/df$sup.parce
head(df)

#ii. la densidad a nivel "de rodal/ha" (N), por parcela
nha.ppar<-tapply(df$fe,df$parce,sum)
nha.ppar


#==============================
#2) Estimacion de la altura
#==============================
#==============================
#2a) Ajuste modelo altura-diametro
#==============================
#datos...
descstat(data=df,y=c("dap","atot"),decnum = 3)
#5a) Ajuste de modelo de altura
#solo arboles con registro de altura
df1 <- na.omit(df)
head(df1)
#grafico de dispersion arboles muestra
plot(atot~dap,data=df1)
plot(atot~dap,data=df1,xlab="Diametro (cm)",ylab="Altura (m)",
     las=1,col="blue")
#el efecto de la escala en los graficos, compare lo siguiente
plot(atot~dap,data=df1,xlim=c(0,30),     ylim=c(0,25))

n.ajumodh<-nrow(df1); n.ajumodh

##recuerde, dos formas de ajustar un modelo estadistico
#h_i=beta_0 + beta_1 ln(1/(1+(d/10)))+varepsilon_i
#i) alternativa que crea columnas del modelo en los datos
df1$transf.d<-log(1/(1+(df1$dap/10)))
m1.largo<- lm(atot~transf.d,data=df1)
summary(m1.largo)
sigma.hat.1<-summary(m1.largo)$sigma
e.media.gral<-100*sigma.hat.1/mean(df1$atot)
e.media.gral

#ii) alternativa que no necesita que se creen
# las columnas del modelo en los datos
m1 <- lm(atot ~ I(log(1/(1+(dap/10)))), data=df1)
summary(m1)

#==============================
#2b) Predecir altura a arboles no muestra
#==============================
#predecir las alturas con el modelo
##modelo dendrometrico: conservar las alturas medidas, y solo
# predecir a las observaciones no medidas.
#como logramos lo anterior?
df$h.aju <- predict(m1, newdata = df)
summary(df$h.aju)
df$hf <- df$h.aju

#porcion de arboles donde no se midio la altura
df0 <- df[is.na(df$atot),]
dim(df0)
head(df0)
tail(df0)
#porcion de arboles donde si se midio la altura
df1 <- df[!is.na(df$atot),]
dim(df1)
head(df1)
df1$hf <- df1$atot
#finalmente tenemos el tree list o listado de arboles con todas las variables
# necesarias
trl <- rbind(df0,df1)
dim(trl)
head(trl)
###termino de prediccion segun modelo dendrometrico
# establecido para la altura

summary(trl$hf)

#==============================
#3) Estimacion de volumen individual
#==============================
#i. estimacion de volumen (alternativa simple, factor de forma)
ff <- 0.3 #factor de forma
#ii. calculo del volumen de cada arbol
trl$v <- gtree(trl$dap)*trl$hf*ff
summary(trl$v)


#==============================
#4) Revisando el listado de arboles
#==============================
head(trl)
str(trl)

#==============================
#5) Calculo de variables de estado de rodal
# por parcela
#==============================
#funcion standvar, del paquete biometrics
varrod.ppar<-standvar(data=trl,plot.id ="parce",plot.area="sup.parce",
                      d="dap",h="hf",y=c("v"))
varrod.ppar


#==============================
# estadistica descriptiva muestreo 

descstat(data=varrod.ppar,y=c("nha","gha","dg","vha"))

#guardando las medias de las variables de estado de rodal
nha.med <- mean(varrod.ppar$nha);nha.med;
gha.med <- mean(varrod.ppar$gha);gha.med;
vha.med <- mean(varrod.ppar$vha);vha.med;

#==============================
#6) Tabla de rodal del muestreo (i.e., tabla
# de rodal media)
#==============================
#i. sobre amplitud de clases de diametros a emplear
range(trl$dap)
diff(range(trl$dap))/2
w.amp <- 2
#ii. asigna clase diametrica a cada arbol
## funcion assigncl() de paquete datana
trl<-assigncl(data=trl,variable = "dap",wclass = w.amp)
head(trl)
unique(trl$dap.cl)
sort(unique(trl$dap.cl))
length(unique(trl$dap.cl))

#6a) Tabla de rodal, por parcela
trod.pplot<-standtab(data = trl, plot.area = "sup.parce",
                    y.for.class = "dap",yclass.amp = w.amp,
                    plot.id="parce",out.byplotid=TRUE)

head(trod.pplot,14)
tail(trod.pplot,14)
#tabla de rodal media
trod.med<-tapply(trod.pplot$nha.cl,trod.pplot$dap.cl,mean)
#comparando 
sum(trod.med)
nha.med

#6b. Tabla de rodal del muestreo (media)
trod<-standtab(data = trl, plot.area = "sup.parce",
                    y.for.class = "dap",yclass.amp = w.amp,
                    plot.id="parce",out.byplotid=FALSE)
trod

#comparando 
sum(trod$nha.cl)
nha.med

#==============================
#7) Grafico de distribucion diametrica media
#==============================
barplot(trod$nha.cl,las=1,col="green",
        xlab="Clase diametrica (cm)", ylab="Densidad (arb/ha)",
        names.arg = trod$dap.cl)
abline(h=0)


head(trl)
#==============================
#8) Tabla de rodal y existencias 
#==============================
#8a) por parcela
tre.pplot<-standtab(data=trl,plot.area="sup.parce",y.for.class = "dap",
              yclass.amp = w.amp,want.basal.area = TRUE,
              htree.var = "hf",y="v",vtree.var = "v",
              plot.id="parce",out.byplotid=TRUE)

head(tre.pplot,14)
tail(tre.pplot,14)

#8b) tabla de rodal y existencias media del muestreo
##camino largo, por ejemplo con gha
tre.g.med<-tapply(tre.pplot$gha.cl,trod.pplot$dap.cl,mean)
#comparando 
sum(tre.g.med)
gha.med

##camino largo, por ejemplo con vha
tre.v.med<-tapply(tre.pplot$vha.cl,trod.pplot$dap.cl,mean)
#comparando 
sum(tre.v.med)
vha.med

tre<-standtab(data=trl,plot.area="sup.parce",y.for.class = "dap",
              yclass.amp = w.amp,want.basal.area = TRUE,
              htree.var = "hf",y="v",vtree.var = "v",
              plot.id="parce",out.byplotid=FALSE)

tre

#==============================
#7. Calculo de alt. media y volumen por parcela.
#==============================
#7a). altura media (Hm) por parcela
hmed.ppar<-tapply(trl$hf,trl$parce,mean)
hmed.ppar

#7b) volumen por parcela
#i. estimacion de volumen (alternativa simple, factor de forma)
ff <- 0.3 #factor de forma
#ii. calculo del volumen de cada arbol
trl$v <- trl$g*trl$hf*ff
#iii. volumen de cada arbol expandido a la hectarea
trl$varb.ha <- trl$v * trl$fe
#iv. volumen basal por parcela
vha.ppar<-tapply(trl$varb.ha,trl$parce,sum)
vha.ppar

#variables de estado de rodal por parcela
Hm<-hmed.ppar;V<-vha.ppar
tab.out2<-cbind(tab.out,Hm,V)
tab.out2

descstat(data=df,y=c("dap","atot"),decnum = 3)

descstat(data=tab.out2,y=c("N","G","Dg"),decnum = 3)


#guardando la media de la altura para el muestreo
h.med <- mean(tab.out2$Hm)

#guardando la media del volumen para el muestreo
vha.med <- mean(tab.out2$V)
tab.out2

#==============================
#8) Tabla de rodal y existencia media
#==============================
#8a) altura media por clase diametrica
hmed.cd<-tapply(trl$hf, trl$dap.cl, mean)
hmed.cd

#8b) Volumen medio del rodal por clase diametrica
trl$varb.muestreo <- trl$v * trl$fe.muestreo
vha.cd<-tapply(trl$varb.muestreo, trl$dap.cl, sum)
vha.cd
sum(vha.cd)
#comparar con
vha.med

nha.cd
cd<-as.numeric(rownames(trodal)) 
nha.cd
tab.rodale <- data.frame(cd,nha.cd,gha.cd,hmed.cd,vha.cd)
tab.rodale

#ordenar una dataframe
tab.rodale <- tab.rodale[order(tab.rodale$cd),]
#tab.rodale
#alt. media del rodal
hmed.tr <- sum(tab.rodale$nha.cd*tab.rodale$hmed.cd)/nha.med
hmed.tr
ult.fila <- data.frame(cd="Total",nha.cd=nha.med,gha.cd=gha.med,hmed.cd=hmed.tr,vha.cd=vha.med)
tremedia.total <- rbind(tab.rodale,ult.fila)
tremedia.total
                           
##Preguntas:
# - si se varia el modelo dendrometrico, y se emplee el modelo 
# ajustado de altura, para todos los arboles del muestreo. Como varia
# la estimacion del volumen por parcela, y el medio?
# sus resultados a nivel del muestreo con los obtenidos hasta ahora.
# - ajuste un modelo lineal simple de altura (h=b0+b1d), y compare
# sus resultados a nivel del muestreo con los obtenidos hasta ahora.
# - Calcule la altura dominante para cada parcela.

#╔═════════════════╗
#║ Fin del script! ║
#║ Atte.           ║
#║ El profesor     ║
#╚═════════════════╝
