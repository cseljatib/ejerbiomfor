## Script: "compe2.r"            /
## Sobre: Calculo del BAL, usando una funcion.   /
## BAL es el area basal en los arboles de mayor diametro que el sujeto.
#
#------------------------------------------------------------/ 
##
## Profesor: Christian Salas Eljatib
## E-mail: cseljatib AT gmail DOT com
## Web: https://eljatib.com
#======================================

## I. Datos
library(biometrics)
## revisar la metadata de
#?treelistinve
df<-subset(treelistinve,plot==16)
head(df)
sup.parce <- df$plot.size[1]
names(df)
dim(df)
df<-data.frame(dbh=df[,"dbh"])
##@@@Fin a seccion de lectura de los datos

##* calculo del area basal
df$g <- gtree(x=df$dbh)

#expandiendo a la hectarea
df$fe <- 10000/sup.parce
df$gtree.ha <- df$g*df$fe
gha<-sum(df$gtree.ha); gha

#aplicando la funcion "bal" para calcular el bal
df$bal <- bal(df$gtree.ha)
head(df)

####
#datos ordenados segun el area basal de cada arbol
df0 <- df[with(df, order(g)),]
df0

plot(bal~dbh,data=df0,type="b",las=1)
abline(h=0,col="gray")
abline(h=gha,col="gray",lty=2)

#╔═════════════════╗
#║ Fin del script! ║
#║ Atte.           ║
#║ El profesor     ║
#╚═════════════════╝
