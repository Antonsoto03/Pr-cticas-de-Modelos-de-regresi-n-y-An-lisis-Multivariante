#Practica Tema 2
#Laboratorio 3 sesión2

bonds <- read.table("bonds.txt", header=TRUE)
head(bonds)
attach(bonds)

#0. AJUSTE
windows()
plot(BidPrice~ CouponRate, pch=19)
modelo <- lm(BidPrice~ CouponRate)
abline(modelo, lty=2)

#1. VALIDACION
library(car)
#install.packages('lmtest')
library(lmtest)

#NORMALIDADE
#test de shapiro wilk
r_i <- rstandard(modelo)
t_i <- rstudent(modelo)
shapiro.test(r_i)
shapiro.test(t_i)
#Graficamente
hist(r_i)
qqPlot(r_i) #13, 35 observaciones que dan problemas

plot(BidPrice~CouponRate) #diagrama de dispersion
points(CouponRate[c(13,35)], BidPrice[c(13,35)],col=2, pch=19)

#HOMOCEDASTICIDAD
#test DE Breusch-Pagan:
bptest(modelo)
#Test de Harrison- McCabe:
hmctest(modelo)

windows()
plot(r_i ~ CouponRate,pch=19)
abline(h=0, lty=2)
plot(r_i ~ fitted(modelo),pch=19)
abline(h=0, lty=2)

#LINEALIDADE
#Test de Ramsey:
resettest(modelo)

#Test de Harvey- Collier
harvtest(modelo)

#Test contra non parametrica:
#install.packages('sm')
library(sm)
sm.regression(CouponRate, BidPrice, model='linear')

#Graficamente
windows()
plot(BidPrice~fitted(modelo), pch=19)

#DIAGNOSE

#CAPACIDADE DE INFLUENCIA:
n <- length(BidPrice)
p <- 2
leverages <- hat(model.matrix(modelo))
which(leverages > 2*p/n) #4 5 13 35

windows()
plot(BidPrice~CouponRate, pch=19)
ind <- which(leverages>2*p/n)
points(CouponRate[ind], BidPrice[ind], col=2, pch=19)

#Atipicos
r_i <- rstandard(modelo)
t_i <- rstudent(modelo)
which(abs(r_i)>2)
which(abs(t_i)>2)

windows()
plot(BidPrice~CouponRate, pch=19)
ind2 <- which(abs(r_i)>2)
points(CouponRate[ind2], BidPrice[ind2], col=2, pch=19)

#INFLUINTES
cooks.distance(modelo)
round(cooks.distance(modelo), 3)
sort(round(cooks.distance(modelo),3)) #4 35 13

#08-10-2024
windows()
plot(modelo)

windows()
plot(BidPrice~ CouponRate, pch=19)
ind <- c(13,35, 4)
points(CouponRate[ind], BidPrice[ind], col=2, pch=19)

#CONCLUSION: ELiminamos las observaciones 13, 35, 4
#Vamos a eliminar las observaciones 13, 35, 4
#Novo axuste
n <- nrow(bonds)
n <- n-3
ind <- (CouponRate>6)
BidPrice_r <- BidPrice[ind]
CouponRate_r <- CouponRate[ind]
windows()
modelo2 <- lm(BidPrice_r ~ CouponRate_r)
abline(modelo2, lty=2) #No se porqe no va

#Diagnose

#Capacidad de influencia:
leverages <- hat(model.matrix(modelo2))
p <- 2
which(leverages>2*p/n)

#ATIPICOS
which(abs(rstandard(modelo2))>1.96) #32
which(abs(rstudent(modelo2))>1.96) #4, 32

#INFLUIENTES
which(cooks.distance(modelo2)>qf(0.5, p, n-p))
#NO HAY INFLUINTES

#GRÁFICAS DE APOIO: VALIDACION E DIAGNOSE
windows()
plot(modelo2)

#LINEALIDAD
resettest(modelo2) #Non rexeitamos a H0
harvtest(modelo2) #NON rexeitamos
sm.regression(CouponRate_r, BidPrice_r, model='linear')
#Non hay ningun indicio de que los datos no sigan una hipotesis de linealidad

#HOMOCEDASTICIDAD
bptest(modelo2)  #NON rexeitamos
hmctest(modelo2) #NOn rexeitamos

#Normalidad
shapiro.test(rstandard(modelo2)) #Rexeito ou non segun o nivel de significación
shapiro.test(rstudent(modelo2)) #Rexeito ou non segun o nivel de significación



windows()
plot(BidPrice_r~ CouponRate_r, pch=19)
modelo2 <- lm(BidPrice_r~ CouponRate_r)
abline(modelo2, lty=2)

ind <- c(32,1, 4)
points(CouponRate_r[ind], BidPrice_r[ind], col=2, pch=19)

#Hasta aquí la practica do tema 2
