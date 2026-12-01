## Script: "compe1.r"                        /
## Sobre: Calculo del BAL                         /
## BAL es el area basal en los arboles de mayor  /
##  diametro que el sujeto.                     /
#                                              /
#---------------------------------------------/ 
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

#distribucion diametrica
hist(df$dbh)

#distribucion del area basal
hist(df$g)

#expandiendo a la hectarea
df$fe <- 10000/sup.parce
df$gtree.ha <- df$g*df$fe
df0<-df[,c("dbh","g","gtree.ha")]
####
df2 <- df0[with(df0, order(gtree.ha)),]
df2

#el area basal acumulada 
df2$acu.gtree.ha <-cumsum(df2$gtree.ha)
#el area basal del rodal, en m2/ha
gha <- max(df2$acu.gtree.ha); gha
#lo mismo se puede obtener con
sum(df2$gtree.ha)
#proporcion del area basal acumulada-ordenada
df2$p.acu.gtree.ha <- df2$acu.gtree.ha/gha
#el BAL
df2$bal <- gha*(1-df2$p.acu.gtree.ha)
#todo ordenado
df2

####
plot(bal~dbh,data=df2,type="b",las=1)
abline(h=0,col="gray")
abline(h=gha,col="gray",lty=2)

#╔═════════════════╗
#║ Fin del script! ║
#║ Atte.           ║
#║ El profesor     ║
#╚═════════════════╝
