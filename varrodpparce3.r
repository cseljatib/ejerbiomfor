##* ==================================================*#
##! Script: "varrodpparce3.r"
##+ In short: 'variables de rodal por parcela'       *#
##+ ocupando el paquete biometrics
##* Sobre:  Calcula variables de estado de rodal     *#
##  a partir de datos a nivel de arbol en varias    *#
##  parcelas de muestreo. El script se organiza como*#
##  sigue:                                          *#
##-  1. Calculo de densidad y area basal por parcela.*#
##+  2. Ajusta un modelo de altura-diametro (inv.d)  *#
##-  3. Predice altura, con modelo anterior, a los   *# 
##  arboles no-muestra.                             *#
##-  4. Predice el volumen individual, con un modelo*#
##  para la especie                                 *# 
##  arboles no-muestra.                             *#
##-  5. Calculo de alt. media y volumen por parcela. *#
##                                                  *#
##> Profesor: Christian Salas Eljatib                *#
## E-mail: cseljatib AT gmail DOT com               *#
##? Web: https://eljatib.org                         *#
##* ==================================================*#
#~~~~~~~
#Datos a emplear
library(datana)
library(biometrics)
head(radiatapl2)
#?radiatapl2
#~~~~~~~

sup.plantacion<-45 #ha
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
#1) Calculo de N por parcela
#==============================
#1a) densidad por parcela
#i. factor de expansion
df$fe <- 10000/df$sup.parce
head(df)

#ii. la densidad a nivel "de rodal/ha" (N), por parcela
nha.ppar<-tapply(df$fe,df$parce,sum)
nha.ppar

nha.med<-mean(nha.ppar)
nha.med

#==============================
#2) Estimacion de la altura individual
#==============================
#==============================
#2a) Ajuste modelo altura-diametro
#==============================
#datos...
descstat(data=df,y=c("dap","atot"))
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

##- Recuerde, dos formas de ajustar un modelo estadistico
## h_i=beta_0 + beta_1 (1/d)+varepsilon_i
##+ (i) alternativa que crea columnas del modelo en los datos
df1$transf.d<-1/df1$dap
m1.largo<- lm(atot~transf.d,data=df1)
summary(m1.largo)
sigma.hat.1<-summary(m1.largo)$sigma
e.media.gral<-100*sigma.hat.1/mean(df1$atot)
e.media.gral

##+ (ii) alternativa que no necesita que se creen
# las columnas del modelo en los datos
m1 <- lm(atot ~ I(1/dap), data=df1)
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
df$h.final <- df$h.aju

#porcion de arboles donde no se midio la altura
df0 <- df[is.na(df$atot),]
dim(df0)
head(df0)
tail(df0)
#porcion de arboles donde si se midio la altura
df1 <- df[!is.na(df$atot),]
dim(df1)
head(df1)
df1$h.final <- df1$atot
#finalmente tenemos el tree list o listado de arboles con todas las variables
# necesarias
trl <- rbind(df0,df1)
dim(trl)

###termino de prediccion segun modelo dendrometrico
# establecido para la altura

summary(trl$h.final)

#==============================
#3) Estimacion de volumen individual
#==============================
## v=b0+b1*(d^2*h), donde
## b0.hat=0.0195213, b1.hat=0.0000282, d es el dap en cm, h es la
## altura total en m, y v es el volumen total en m3scc.
trl$v<-0.0195213+0.0000282*(trl$dap^2*trl$h.final)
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
                  d="dap",h="h.final",y=c("v"))
varrod.ppar

dim(varrod.ppar)

#estadigrafos
descstat(data=varrod.ppar,y=c("nha","gha","dg","hdom","vha"))

descstat(data=varrod.ppar,y=c("nha","gha","dg","hdom","vha"),full=TRUE)

##+ ===============================

##+ ===============================

#╔═════════════════╗
#║ Fin del script! ║
#║ Atte.           ║
#║ El profesor     ║
#╚═════════════════╝
