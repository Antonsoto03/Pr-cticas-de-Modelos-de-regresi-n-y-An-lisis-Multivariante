#PRACTICA DO TEMA 3
setwd("~/MATEMATICAS/Cuarto/Primercuatri/Regresión/Practica4/Material para a práctica-20241014")

bridge <- read.table("bridge.txt", header=TRUE)
head(bridge)
attach(bridge)
windows()
par(mfrow=c(2,3))
for (k in 1:6) {
  plot(bridge[,k+1], pch=19, main=names(bridge)[k+1])
}

#1
modelo <- lm(log(Time)~ log(DArea)+ log(CCost)+ log(Dwgs)+ log(Length)+ log(Spans))
summary(modelo)

#Validacion e diagnose:
windows()
plot(modelo)

#Normalidade
shapiro.test(rstandard(modelo))
shapiro.test(rstudent(modelo))
#Podemos asumir normalidade

#Homocedasticidade
library(lmtest)
bptest(modelo)
hmctest(modelo)

#Linealidade
plot(log(Time)~ fitted(modelo), pch=19)
resettest(modelo)
harvtest(modelo)
library(sm)

sm.regression(log(Time), rstandard(modelo), model='linear')

#Cal é a observacion 22?
plot(log(Time)~ fitted(modelo), pch=19)
points(fitted(modelo)[22], log(Time)[22], col=2, pch=19)

#2. Hai colinealide?
#Miramos as correlacions
x <- cbind(log(DArea), log(CCost), log(Dwgs), log(Length), log(Spans))
colnames(x) <- c("log(DArea)", "log(CCost)", "log(Dwgs)", "log(Length)", "log(Spans)")
cor(x)
round(cor(x),3)
#install.packages('ggcorrplot')
library(ggcorrplot)
corr_matrix <- round(cor(x),3)
windows()
ggcorrplot(corr_matrix, hc.order= TRUE, type='lower', lab=TRUE)

#Factor de inflación da varianza (VIF)
VIF <- c()
VIF["logDArea"] <- 1/(1- cor(log(DArea),fitted(lm(log(DArea)~(log(CCost)+ log(Dwgs)+ log(Length)+ log(Spans)))))^2)
VIF["logCCost"] <- 1/(1- cor(log(CCost),fitted(lm(log(CCost)~(log(DArea)+ log(Dwgs)+ log(Length)+ log(Spans)))))^2)
VIF["logDwgs"] <- 1/(1- cor(log(Dwgs),fitted(lm(log(Dwgs)~(log(DArea)+ log(CCost)+ log(Length)+ log(Spans)))))^2)
VIF["logLength"] <- 1/(1- cor(log(Length),fitted(lm(log(Length)~(log(DArea)+ log(Dwgs)+ log(CCost)+ log(Spans)))))^2)
VIF["logSpans"] <- 1/(1- cor(log(Spans),fitted(lm(log(Spans)~(log(DArea)+ log(Dwgs)+ log(Length)+ log(CCost)))))^2)
VIF

#3. Simplificación do modelo:
step(modelo)

modelo_simplificado <- step(modelo)
modelo_simplificado
summary(modelo_simplificado)

#Colinealidade?
#correlacions:
x <- x[,c(2,3,5)]
head(x)
round(cor(x),3)

#Factor de inflacción da varianza VIF:
VIF <- c()
VIF["logCCost"] <- 1/ (1- cor(log(CCost), fitted(lm(log(CCost)~ log(Dwgs)+ log(Spans))))^2)
VIF["logDwgs"] <- 1/ (1- cor(log(Dwgs), fitted(lm(log(Dwgs)~ log(CCost)+ log(Spans))))^2)
VIF["logSpans"] <- 1/ (1- cor(log(Spans), fitted(lm(log(Spans)~ log(Dwgs)+ log(CCost))))^2)
VIF
m1
summary(m1)
m2
summary(m2)
m3 <- lm(log(Time)~log(CCost)+log(Dwgs)) #0.7459
summary(m3)

#Criterios de significacion:
summary(modelo_simplificado)
modelo_simplificado2 <- lm(log(Time)~)

x <- x[,c(2,3)]
round(cor(x),3)

#Factor de inflaccion da varianza:
VIF <- c()
VIF["logDwgs"] <- 1/ (1- cor(log(Dwgs), log(Spans))^2)
VIF["logSpans"] <- 1/ (1- cor(log(Spans), log(Dwgs))^2)

VIF
modelo_simplificado2


#Validacion e diagnose
windows()
plot(modelo_simplificado2)

bptest(modelo_simplificado2)
hmctest(modelo_simplificado2)
shapiro.test(rstandard(modelo_simplificado2))
shapiro.test(rstudent(modelo_simplificado2))

resettest(modelo_simplificado2)
harvtest(modelo_simplificado2)
sm.regression(cbind(log(Dwgs),log(Spans)), log(Time), model='linear', panel= TRUE)
#install.packages("rpanel")
library(rpanel)

#######################################3
